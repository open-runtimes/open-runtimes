<?php

require 'vendor/autoload.php';

use GuzzleHttp\Client;

$client = new Client([
    'base_uri' => 'https://dummyjson.com',
]);

return function ($context) use ($client) {
    $action = $context->req->headers['x-action'];

    switch ($action) {
        case 'plaintextResponse':
            return $context->res->text('Hello World 👋');
        case 'jsonResponse':
            return $context->res->json(['json' => true, 'message' => 'Developers are awesome.']);
        case 'customCharsetResponse':
            return $context->res->text('ÅÆ', 200, ['content-type' => 'text/plain; charset=iso-8859-1']);
        case 'uppercaseCharsetResponse':
            return $context->res->text('ÅÆ', 200, ['content-type' => 'TEXT/PLAIN']);
        case 'multipartResponse':
            return $context->res->text('--12345
Content-Disposition: form-data; name="partOne"

Why just have one part?
--12345
Content-Disposition: form-data; name="partTwo"

When you can have two!
--12345--', 200, ['content-type' => 'multipart/form-data; boundary=12345']);
        case 'redirectResponse':
            return $context->res->redirect('https://github.com/');
        case 'emptyResponse':
            return $context->res->empty();
        case 'noResponse':
            $context->res->text('This should be ignored, as it is not returned.');
            break;
        case 'doubleResponse':
            $context->res->text('This should be ignored.');

            return $context->res->text('This should be returned.');
        case 'enforcedHeaders':
            return $context->res->json([
                'x-custom' => $context->req->headers['x-custom'],
                'x-custom-uppercase' => $context->req->headers['x-custom-uppercase'],
                'x-open-runtimes-custom' => $context->req->headers['x-open-runtimes-custom'],
            ]);
        case 'headersResponse':
            return $context->res->text('OK', 200, [
                'first-header' => 'first-value',
                'second-header' => $context->req->headers['x-open-runtimes-custom-in-header'] ?? 'missing',
                'cookie' => $context->req->headers['cookie'] ?? 'missing',
                'x-open-runtimes-custom-out-header' => 'third-value',
            ]);
        case 'statusResponse':
            return $context->res->text('FAIL', 404);
        case 'requestMethod':
            return $context->res->text($context->req->method);
        case 'requestUrl':
            return $context->res->json([
                'url' => $context->req->url,
                'port' => $context->req->port,
                'path' => $context->req->path,
                'query' => $context->req->query,
                'queryString' => $context->req->queryString,
                'scheme' => $context->req->scheme,
                'host' => $context->req->host,
            ]);

            return $context->res->text($context->req->url);
        case 'rawRequest':
            $raw = $context->req->raw;

            return $context->res->json([
                'method' => $raw->getMethod(),
                'path' => $raw->server['path_info'],
                'bodyText' => $raw->rawContent(),
                'controlHeader' => $raw->header['x-open-runtimes-custom-header'] ?? '',
            ]);
        case 'requestHeaders':
            return $context->res->json($context->req->headers);
        case 'requestBodyText':
            return $context->res->text($context->req->bodyText);
        case 'requestBodyJson':
            return $context->res->json($context->req->bodyJson);
        case 'requestBodyBinary':
            return $context->res->binary($context->req->bodyBinary);
        case 'requestBodyTextAuto':
            return $context->res->text($context->req->body);
        case 'requestBodyJsonAuto':
            return $context->res->json($context->req->body);
        case 'binaryResponse1':
            $bytes = pack('C*', ...[0, 10, 255]);

            return $context->res->binary($bytes); // int[]
        case 'binaryResponse2':
            $bytes = pack('C*', ...[0, 20, 255]);

            return $context->res->binary($bytes); // Just a filler
        case 'binaryResponse3':
            $bytes = pack('C*', ...[0, 30, 255]);

            return $context->res->binary($bytes); // Just a filler
        case 'binaryResponse4':
            $bytes = pack('C*', ...[0, 40, 255]);

            return $context->res->binary($bytes); // Just a filler
        case 'binaryResponse5':
            $bytes = pack('C*', ...[0, 50, 255]);

            return $context->res->binary($bytes); // Just a filler
        case 'binaryResponseLarge':
            $hash = md5($context->req->bodyBinary);

            return $context->res->text($hash, 200, [
                'x-method' => $context->req->method,
            ]);
        case 'streamResponse':
            return $context->res->sendStream((function () use ($context) {
                $context->log('Stream log.');
                yield "first\n";
                \sleep(1);
                yield "second\n";
                \sleep(1);
                yield "third\n";
            })(), 201, ['x-stream' => 'yes']);
        case 'streamException':
            return $context->res->sendStream((function () {
                yield "first\n";
                throw new Exception('Stream failed');
            })());
        case 'streamTimeout':
            \sleep(1);

            return $context->res->sendStream((function () {
                yield "first\n";
                \sleep(5);
                yield "second\n";
            })());
        case 'streamActive':
            return $context->res->sendStream((function () {
                for ($i = 0; $i < 8; $i++) {
                    yield "tick\n";
                    \usleep(500000);
                }
            })());
        case 'streamEmpty':
            return $context->res->sendStream((function () {
                yield from [];
            })(), 200);
        case 'streamSingle':
            return $context->res->sendStream((function () {
                yield "only\n";
            })());
        case 'streamLong':
            return $context->res->sendStream((function () {
                for ($i = 0; $i < 10000; $i++) {
                    yield "chunk-{$i}\n";
                }
            })());
        case 'streamBinary':
            return $context->res->sendStream((function () {
                yield pack('C*', ...range(0, 127));
                yield pack('C*', ...range(128, 255));
            })());
        case 'streamJson':
            return $context->res->sendStream((function () {
                for ($n = 1; $n <= 3; $n++) {
                    if ($n > 1) {
                        \usleep(100000);
                    }
                    yield \json_encode(['n' => $n])."\n";
                }
            })(), 200, ['content-type' => 'application/x-ndjson']);
        case 'streamErrorStart':
            return $context->res->sendStream((function () {
                throw new Exception('Stream failed early');
                yield;
            })());
        case 'envVars':
            $var = getenv('CUSTOM_ENV_VAR');
            $emptyVar = getenv('NOT_DEFINED_VAR');

            return $context->res->json([
                'var' => $var === false ? null : $var,
                'emptyVar' => $emptyVar === false ? null : $emptyVar,
            ]);
        case 'logs':
            \var_dump('Native log');
            $context->log('Debug log');
            $context->error('Error log');

            $context->log('Log+With+Plus+Symbol');

            $context->log(42);
            $context->log(4.2);
            $context->log('true'); // true logs as 1

            $context->log(['objectKey' => 'objectValue']);
            $context->log(['arrayValue']);

            $context->log(\str_repeat('A', 9000));
            $context->error(\str_repeat('B', 9000));

            return $context->res->text('');
        case 'library':
            $response = $client->request('GET', '/todos/'.$context->req->bodyRaw, [
                'headers' => ['Accept-Encoding' => 'identity;q=0'],
            ]);

            $todo = \json_decode($response->getBody()->getContents(), true);

            return $context->res->json(['todo' => $todo]);
        case 'timeout':
            $context->log('Timeout start.');
            \sleep(3);

            $context->log('Timeout end.');

            return $context->res->text('Successful response.');
        case 'deprecatedMethods':
            return $context->res->send($context->req->bodyRaw);
        case 'deprecatedMethodsUntypedBody':
            return $context->res->send(50);
        case 'deprecatedMethodsBytesBody':
            // Buffer from base64. It's content as MD5 is 2a8fdeea08e939e9a7c05653544a1374
            $image = \base64_decode('iVBORw0KGgoAAAANSUhEUgAAABAAAAAQCAMAAAAoLQ9TAAAAAXNSR0IB2cksfwAAAAlwSFlzAAAsSwAALEsBpT2WqQAAAMlQTFRFAAAA/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu+zZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZu/Tdt/TZv/TZu/TZu/TZu/TZu/TZu/TZu/TZu/TZv/TZv/TZu/TZu/TZu/TZu/TZu/TZu/Tdv/TZu/TZuuSxTMwAAAEN0Uk5TABN71PrYkxIu5P/jNyDf60XK3vkOWv11JiVsYazyawE8zInhtgd8bXTitQaw8WcBHMbPXP7pciMWIDLd1yIx5hWA/BXEE2wAAACqSURBVHicXY7PCwFxEMXfkxVKkVDbHrb2YMVBOZM/Xzk52AO1tYpNSdRGfhTzne8qvMM085mZ1yMAiky5wQxAWUZtmSmo8QkrhyeD63J5rxZ5ldvCAWzJoSNfPL+Axhb0jmiSCeCLE2MwSOFyraYdre0M3ko9u5c/EG4U9BL5Xpp2ECsQ04BcAEObjyNG6NvseV5/D1RC5mkl+niX4kuymXD+CzDlozT7gDdmIiQgwIp6VQAAAABJRU5ErkJggg==');

            return $context->res->send($image, 200, [
                'content-type' => 'image/png',
            ]);
        case 'spreadOperatorLogs':
            $engine = 'open-runtimes';
            $context->log('engine:', $engine);
            $context->error('engine:', $engine);

            return $context->res->text('OK');
        case 'errorTest':
            $context->log('Before error...');
            throw new Exception('Error!');
        case 'fatalError':
            require __DIR__.'/fatal.php';
        default:
            throw new Exception('Unknown action');
    }
};
