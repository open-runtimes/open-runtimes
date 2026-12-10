<?php

require 'vendor-server/autoload.php';
require_once 'types.php';
require_once 'logger.php';
require_once 'config.php';

// Use the native curl hook instead of the userland one bundled in
// SWOOLE_HOOK_ALL. The userland hook only maps a fixed set of curl options and
// throws on the rest, so HTTP clients that touch newer options break under it
// (e.g. Guzzle 7.x sets CURLOPT_PREREQFUNCTION). The native hook defers to real
// curl, so it stays coroutine-friendly while supporting the full option set.
Swoole\Runtime::enableCoroutine($flags = (SWOOLE_HOOK_ALL | SWOOLE_HOOK_NATIVE_CURL) & ~SWOOLE_HOOK_CURL);
$payloadSize = 20 * 1024 * 1024;
$server = new Swoole\HTTP\Server("0.0.0.0", 3000);
$server->set([
    'package_max_length' => $payloadSize,
    'buffer_output_size' => $payloadSize,
    'reload_async' => true,
    'max_wait_time' => 30,
]);

const USER_CODE_PATH = '/usr/local/server/src/function';

$config = new Config();
$userFunction = null;
$activeRequests = [];

$fatalShutdownHandler = function () use (&$activeRequests): void {
    $error = \error_get_last();
    $fatalTypes = [E_ERROR, E_PARSE, E_CORE_ERROR, E_COMPILE_ERROR, E_USER_ERROR];

    if ($error === null || !\in_array($error['type'], $fatalTypes, true)) {
        return;
    }

    $message = \sprintf(
        '%s in %s:%d',
        $error['message'],
        $error['file'],
        $error['line']
    );

    // A fatal error terminates the worker, so none of its active requests can continue.
    foreach ($activeRequests as $request) {
        $logger = $request['logger'];
        $response = $request['response'];

        try {
            $logger->write([$message], Logger::TYPE_ERROR);
        } catch (\Throwable) {
        }

        try {
            $logger->end();
        } catch (\Throwable) {
        }

        try {
            $response->header('x-open-runtimes-log-id', $logger->id);
            $response->status(500);
            $response->end('');
        } catch (\Throwable) {
        }
    }
};

$server->on('WorkerStart', function () use ($fatalShutdownHandler): void {
    \register_shutdown_function($fatalShutdownHandler);
});

$action = function (Logger $logger, mixed $req, mixed $res) use (&$userFunction, $config) {
    $requestHeaders = $req->header;

    $cookieHeaders = [];
    foreach (($req->cookie ?? []) as $key => $value) {
        $cookieHeaders[] = "{$key}={$value}";
    }

    if (!empty($cookieHeaders)) {
        $requestHeaders['cookie'] = \implode('; ', $cookieHeaders);
    }

    $timeout = $requestHeaders['x-open-runtimes-timeout'] ?? '';
    $safeTimeout = null;

    if ($timeout) {
        if (!\is_numeric($timeout) || \intval($timeout) === 0) {
            $res->status(500);
            $res->end('Header "x-open-runtimes-timeout" must be an integer greater than 0.');
            return;
        }

        $safeTimeout = \intval($timeout);
    }

    if ($config->secret !== '' && ($requestHeaders['x-open-runtimes-secret'] ?? '') !== $config->secret) {
        $res->status(500);
        $res->end('Unauthorized. Provide correct "x-open-runtimes-secret" header.');
        return;
    }

    $path = $req->server['path_info'];
    $scheme = ($requestHeaders['x-forwarded-proto'] ?? 'http');
    $defaultPort = $scheme === 'https' ? '443' : '80';
    $query = [];

    $hostHeader = ($requestHeaders['host'] ?? '');
    if (\str_contains($hostHeader, ':')) {
        $pair = \explode(':', $hostHeader);
        $host = $pair[0];
        $port = \intval($pair[1]);
    } else {
        $host = $hostHeader;
        $port = \intval($defaultPort);
    }

    $queryString = $req->server['query_string'] ?? '';
    foreach (\explode('&', $queryString) as $param) {
        $pair = \explode('=', $param, 2);
        if (!empty($pair[0])) {
            $query[$pair[0]] = $pair[1] ?? '';
        }
    }

    $url = $scheme . '://' . $host;

    if ($port !== \intval($defaultPort)) {
        $url .= ':' . \strval($port);
    }

    $url .= $path;

    if (!empty($queryString)) {
        $url .= '?' . $queryString;
    }

    $context = new RuntimeContext($logger);
    $context->req->raw = $req;
    $context->req->bodyBinary = $req->getContent();
    $context->req->method = $req->getMethod();
    $context->req->url = $url;
    $context->req->path = $path;
    $context->req->port = $port;
    $context->req->host = $host;
    $context->req->scheme = $scheme;
    $context->req->query = $query;
    $context->req->queryString = $queryString;
    $context->req->headers = [];

    foreach ($requestHeaders as $header => $value) {
        if (!(\str_starts_with(\strtolower($header), 'x-open-runtimes-'))) {
            $context->req->headers[\strtolower($header)] = $value;
        }
    }

    foreach ($config->headers as $key => $value) {
        $context->req->headers[\strtolower($key)] = \strval($value);
    }

    $context->req->headers = array_change_key_case($context->req->headers);

    $output = null;

    $entrypoint = $config->entrypoint;
    $entrypointPath = USER_CODE_PATH . '/' . $entrypoint;

    // Guard: Check file exists
    if (!\file_exists($entrypointPath)) {
        $context->error('Failed to load entrypoint, file ' . $entrypoint . ' does not exist.');
        $output = $context->res->text('', 503);
    }

    // Guard: Try to load module
    if ($output === null) {
        try {
            if ($userFunction === null) {
                $userFunction = include($entrypointPath);
            }

            if (!is_callable($userFunction)) {
                throw new \TypeError("Function signature invalid. Did you forget to export a 'main' function?");
            }
        } catch (\ParseError $e) {
            $context->error('Syntax error in ' . $e->getFile() . ':' . $e->getLine() . ': ' . $e->getMessage());
            $output = $context->res->text('', 503);
            $userFunction = null;
        } catch (\TypeError $e) {
            $context->error($e->getMessage());
            $output = $context->res->text('', 503);
            $userFunction = null;
        } catch (\Throwable $e) {
            $context->error('Failed to load module: ' . $e->getMessage());
            $output = $context->res->text('', 503);
            $userFunction = null;
        }
    }

    // Execute user function
    if ($output === null && $userFunction !== null) {
        $execute = function () use ($userFunction, &$output, $context, $logger) {
            $logger->overrideNativeLogs();
            $output = $userFunction($context);
            // Pull the first chunk before the status is sent, so a source that fails early gets the error response.
            if (isset($output['stream'])) {
                $output['stream'] = new \NoRewindIterator((fn () => yield from $output['stream'])());
                $output['stream']->valid();
            }
            $logger->revertNativeLogs();
        };

        try {
            if ($safeTimeout !== null) {
                $executed = false;
                $failure = null;
                $deadline = \microtime(true) + $safeTimeout;
                Swoole\Coroutine\batch([
                    function () use ($execute, &$executed, &$failure) {
                        // An exception leaving a batch() coroutine is fatal for the worker.
                        try {
                            \call_user_func($execute);
                        } catch (\Throwable $e) {
                            $failure = $e;
                        }
                        $executed = true;
                    }
                ], $safeTimeout);

                if ($failure !== null) {
                    throw $failure;
                }

                if (!$executed) {
                    $context->error('Execution timed out.');
                    $output = $context->res->text('', 500);
                }
            } else {
                \call_user_func($execute);
            }
        } catch (\Throwable $e) {
            $context->error($e->getMessage()."\n".$e->getTraceAsString());
            $context->error('At ' . $e->getFile() . ':' . $e->getLine());
            $output = $context->res->text('', 500);
        }
    }

    if ($output == null) {
        $context->error('Return statement missing. return $context->res->empty() if no response is expected.');
        $output = $context->res->text('', 500);
    }

    $output['body'] ??= '';
    $output['statusCode'] ??= 200;
    $output['headers'] ??= [];

    $headers = \array_change_key_case($output['headers']);

    if (!empty($headers['content-type'])) {
        $headers['content-type'] = \strtolower($headers['content-type']);
    }

    if (!isset($headers['content-type'])) {
        $headers['content-type'] = 'text/plain; charset=utf-8';
    }

    if (!\str_starts_with($headers['content-type'], 'multipart/') && !\str_contains($headers['content-type'], 'charset=')) {
        $headers['content-type'] .= '; charset=utf-8';
    }

    if (isset($output['stream'])) {
        unset($headers['content-length']);
    }

    foreach ($headers as $header => $value) {
        if (!(\str_starts_with($header, 'x-open-runtimes-'))) {
            $res->header($header, $value);
        }
    }

    $res->header('x-open-runtimes-log-id', $logger->id);

    if (isset($output['stream'])) {
        $res->status($output['statusCode']);

        $completed = false;
        $finished = false;
        $timedOut = false;
        // The timeout bounds the first chunk, then each silence of the stream: one that keeps sending runs on
        $written = $safeTimeout !== null ? new Swoole\Coroutine\Channel(1) : null;
        $write = function () use (&$output, $res, $logger, $context, &$completed, &$finished, &$timedOut, $written) {
            $logger->overrideNativeLogs();
            try {
                foreach ($output['stream'] as $chunk) {
                    if ($timedOut) {
                        return;
                    }
                    // Swoole rejects an empty write, and sending nothing must not reset the timeout
                    if ($chunk === '') {
                        continue;
                    }
                    if (!$res->write($chunk)) {
                        return;
                    }
                    $written?->push(true);
                }
                $completed = true;
            } catch (\Throwable $e) {
                $context->error($e->getMessage()."\n".$e->getTraceAsString());
                $context->error('At ' . $e->getFile() . ':' . $e->getLine());
            } finally {
                // Releasing an unfinished generator runs its finally blocks.
                $output = null;
                $logger->revertNativeLogs();
                $finished = true;
                $written?->close();
            }
        };

        if ($safeTimeout !== null) {
            $writer = Swoole\Coroutine::create($write);
            // pop() waits at least 1ms for a timeout of 0 or less, and returns false once the channel closes.
            $idle = \max($deadline - \microtime(true), 0.001);
            while (!$finished && $written->pop($idle) !== false) {
                $idle = $safeTimeout;
            }
        } else {
            \call_user_func($write);
        }

        if (!$finished) {
            $timedOut = true;
            $context->error('Execution timed out.');
            // A source blocked waiting for its next chunk would otherwise keep the writer running
            if (isset($writer)) {
                Swoole\Coroutine::cancel($writer);
            }
        }

        $logger->end();

        if ($completed) {
            $res->end();
        } else {
            $res->close();
        }

        return;
    }

    $logger->end();

    $res->status($output['statusCode']);
    $res->end($output['body']);
};

$server->on("Request", function ($req, $res) use ($action, $config, &$activeRequests) {
    if ($req->server['path_info'] === '/__opr/health') {
        $res->status(200);
        $res->end('OK');
        return;
    }
    if ($req->server['path_info'] === '/__opr/timings') {
        $timings = file_get_contents('/mnt/telemetry/timings.txt');
        $res->header('content-type', 'text/plain; charset=utf-8');
        $res->status(200);
        $res->end($timings);
        return;
    }

    $logger = new Logger($req->header['x-open-runtimes-logging'] ?? '', $req->header['x-open-runtimes-log-id'] ?? '', $config->env, $config->logsDirectory);
    $requestId = \spl_object_id($res);
    $activeRequests[$requestId] = [
        'logger' => $logger,
        'response' => $res,
    ];

    try {
        $action($logger, $req, $res);
    } catch (\Throwable $e) {
        $message = $e->getMessage() . "\n";
        $message .= $e->getTraceAsString() . "\n";
        $message .= 'In ' . $e->getFile() . ':' . $e->getLine() . "\n";

        $logger->write([$message], Logger::TYPE_ERROR);

        $res->header('x-open-runtimes-log-id', $logger->id);
        $logger->end();

        $res->status(500);
        $res->end('');
    } finally {
        unset($activeRequests[$requestId]);
    }
});

$server->on("Start", function () {
    echo("HTTP server successfully started!\n");
});

$server->start();
