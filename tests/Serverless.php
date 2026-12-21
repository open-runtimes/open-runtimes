<?php

namespace Tests;

class Serverless extends Base
{
    public function testPlaintextResponse(): void
    {
        $response = Client::execute(headers: ['x-action' => 'plaintextResponse']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('Hello World 👋', $response['body']);
        self::assertEqualsIgnoringWhitespace('text/plain; charset=utf-8', $response['headers']['content-type']);
    }

    public function testJsonResponse(): void
    {
        $response = Client::execute(headers: ['x-action' => 'jsonResponse']);
        self::assertEquals(200, $response['code']);
        self::assertEqualsIgnoringWhitespace('application/json; charset=utf-8', $response['headers']['content-type']);

        $body = \json_decode($response['body'], true);

        self::assertEquals(true, $body['json']);
        self::assertEquals('Developers are awesome.', $body['message']);

        $body = \json_encode([ "name" => "OpenRntimes", "version" => 3.5, "published" => true, "nested" => [ [ 'object' => 1 ] ] ]);
        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyJson']);
        self::assertEquals(200, $response['code']);
        self::assertStringNotContainsStringIgnoringCase(" ", $response['body']);
        self::assertStringNotContainsStringIgnoringCase("\n", $response['body']);
    }

    public function testContentTypeResponse(): void
    {
        $response = Client::execute(headers: ['x-action' => 'customCharsetResponse']);
        self::assertEquals(200, $response['code']);
        self::assertEqualsIgnoringWhitespace('text/plain; charset=iso-8859-1', $response['headers']['content-type']);

        $response = Client::execute(headers: ['x-action' => 'uppercaseCharsetResponse']);
        self::assertEquals(200, $response['code']);
        self::assertEqualsIgnoringWhitespace('text/plain; charset=utf-8', $response['headers']['content-type']);

        $response = Client::execute(headers: ['x-action' => 'multipartResponse']);
        self::assertEquals(200, $response['code']);
        self::assertEqualsIgnoringWhitespace('multipart/form-data; boundary=12345', $response['headers']['content-type']);
    }

    public function testRedirectResponse(): void
    {
        $response = Client::execute(headers: ['x-action' => 'redirectResponse']);
        self::assertEquals(301, $response['code']);
        self::assertEmpty($response['body']);
        self::assertEquals('https://github.com/', $response['headers']['location']);
    }

    public function testEmptyResponse(): void
    {
        $since = \sprintf('%.6F', \microtime(true));

        $response = Client::execute(headers: ['x-action' => 'emptyResponse']);
        self::assertEquals(204, $response['code']);
        self::assertEmpty($response['body']);

        // A server can still fail after the 204 is sent, and only its own log shows it
        \usleep(500_000);
        $logs = \shell_exec('docker logs --since ' . \escapeshellarg($since) . ' open-runtimes-test-serve 2>&1') ?? '';
        self::assertStringNotContainsStringIgnoringCase('unhandled exception', $logs);
    }

    public function testNoResponse(): void
    {
        $response = Client::execute(headers: ['x-action' => 'noResponse']);
        self::assertEquals(500, $response['code']);
        self::assertEmpty($response['body']);
        self::assertStringContainsString('Return statement missing.', Client::getErrors($response['headers']['x-open-runtimes-log-id']));
    }

    public function testDoubleResponse(): void
    {
        $response = Client::execute(headers: ['x-action' => 'doubleResponse']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('This should be returned.', $response['body']);
    }

    public function testHeadersResponse(): void
    {
        $response = Client::execute(headers: ['x-action' => 'headersResponse', 'x-open-runtimes-custom-in-header' => 'notMissing', 'cookie' => 'cookieName=cookieValue; cookie2=value2; cookie3=value=3; cookie4=val:ue4; cookie5=value5']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('OK', $response['body']);
        self::assertEquals('first-value', $response['headers']['first-header']);
        self::assertEquals('missing', $response['headers']['second-header']);

        $cookies = \explode('; ', $response['headers']['cookie']);
        self::assertCount(5, $cookies);
        self::assertContains("cookieName=cookieValue", $cookies);
        self::assertContains("cookie2=value2", $cookies);
        self::assertContains("cookie3=value=3", $cookies);
        self::assertContains("cookie4=val:ue4", $cookies);
        self::assertContains("cookie5=value5", $cookies);

        self::assertArrayNotHasKey('x-open-runtimes-custom-out-header', $response['headers']);
    }

    public function testStatusResponse(): void
    {
        $response = Client::execute(headers: ['x-action' => 'statusResponse']);
        self::assertEquals(404, $response['code']);
        self::assertEquals('FAIL', $response['body']);
    }

    public function testException(): void
    {
        $response = Client::execute(headers: ['x-action' => 'nonExistingAction']);
        self::assertEquals(500, $response['code']);
        self::assertEmpty($response['body']);
        self::assertEmpty(Client::getLogs($response['headers']['x-open-runtimes-log-id']));
        self::assertStringContainsString('Unknown action', Client::getErrors($response['headers']['x-open-runtimes-log-id']));

        $entrypoint = \getenv('OPEN_RUNTIMES_ENTRYPOINT');

        // Fix for Dart - only has file name
        if(\str_starts_with($entrypoint, 'lib/')) {
            $entrypoint = implode('', explode('lib', $entrypoint, 2));
        }

        self::assertStringContainsString($entrypoint, Client::getErrors($response['headers']['x-open-runtimes-log-id']));
    }

    public function testErrorHandling(): void
    {
        $response = Client::execute(headers: ['x-action' => 'errorTest']);
        $logId = $response['headers']['x-open-runtimes-log-id'];
        $logs = Client::getLogs($logId);
        $errors = Client::getErrors($logId);
        
        self::assertEquals(500, $response['code']);
        self::assertEmpty($response['body']);
        self::assertStringContainsString('Before error...', $logs);
        self::assertStringContainsString('Error!', $errors);
    }

    public function testRequestMethod(): void
    {
        $response = Client::execute(method: 'GET', headers: ['x-action' => 'requestMethod']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('GET', $response['body']);

        $response = Client::execute(method: 'POST', headers: ['x-action' => 'requestMethod']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('POST', $response['body']);

        $response = Client::execute(method: 'PUT', headers: ['x-action' => 'requestMethod']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('PUT', $response['body']);

        $response = Client::execute(method: 'DELETE', headers: ['x-action' => 'requestMethod']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('DELETE', $response['body']);

        $response = Client::execute(method: 'OPTIONS', headers: ['x-action' => 'requestMethod']);
        self::assertEquals(200, $response['code']);
        // Bug in C++ framework makes this an empty string
        // self::assertEquals('OPTIONS', $response['body']);

        $response = Client::execute(method: 'PATCH', headers: ['x-action' => 'requestMethod']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('PATCH', $response['body']);
    }

    public function testRequestUrl(): void
    {
        $response = Client::execute(url: '/', headers: ['x-action' => 'requestUrl']);
        self::assertEquals(200, $response['code']);

        $body = \json_decode($response['body'], true);

        self::assertEquals(3000, $body['port']);
        self::assertEquals('/', $body['path']);
        self::assertIsArray($body['query']);
        self::assertEmpty($body['query']);
        self::assertEquals('', $body['queryString']);
        self::assertEquals('http', $body['scheme']);
        self::assertContains($body['host'], ['localhost', '0.0.0.0', '127.0.0.1', 'open-runtimes-test-serve-secondary', 'open-runtimes-test-serve']);
        self::assertContains($body['url'], ['http://localhost:3000/', 'http://0.0.0.0:3000/', 'http://127.0.0.1:3000/', 'http://open-runtimes-test-serve-secondary:3000/', 'http://open-runtimes-test-serve:3000/']);

        $response = Client::execute(url: '/a/b?c=d&e=f#something', headers: [
            'x-action' => 'requestUrl',
            'x-forwarded-proto' => 'https',
            'host' => 'www.mydomain.com:3001'
        ]);
        self::assertEquals(200, $response['code']);

        $body = \json_decode($response['body'], true);

        self::assertEquals(3001, $body['port']);
        self::assertEquals('/a/b', $body['path']);
        self::assertIsArray($body['query']);
        self::assertCount(2, $body['query']);
        self::assertEquals('d', $body['query']['c']);
        self::assertEquals('f', $body['query']['e']);
        self::assertEquals('c=d&e=f', $body['queryString']);
        self::assertEquals('https', $body['scheme']);
        self::assertEquals('www.mydomain.com', $body['host']);
        self::assertEquals('https://www.mydomain.com:3001/a/b?c=d&e=f', $body['url']);

        $response = Client::execute(url: '/', headers: ['x-action' => 'requestUrl', 'host' => 'www.mydomain.com:80']);
        self::assertEquals(200, $response['code']);
        $body = \json_decode($response['body'], true);
        self::assertEquals(80, $body['port']);
        self::assertEquals('www.mydomain.com', $body['host']);
        self::assertEquals('http://www.mydomain.com/', $body['url']);

        $response = Client::execute(url: '/?a=b&c==d&e=f=g=&h&i=j&&k', headers: ['x-action' => 'requestUrl']);
        self::assertEquals(200, $response['code']);
        $body = \json_decode($response['body'], true);
        self::assertEquals('b', $body['query']['a']);
        self::assertEquals('=d', $body['query']['c']);
        self::assertEquals('', $body['query']['h']);
        self::assertEquals('j', $body['query']['i']);
        self::assertEquals('', $body['query']['k']);
        self::assertArrayNotHasKey('l', $body['query']);

        $response = Client::execute(url: '/', headers: ['x-action' => 'requestUrl', 'host' => 'myapp.com', 'x-forwarded-proto' => 'https']);
        self::assertEquals(200, $response['code']);
        $body = \json_decode($response['body'], true);
        self::assertEquals('myapp.com', $body['host']);
        self::assertEquals(443, $body['port']);
        self::assertEquals('https://myapp.com/', $body['url']);

        $response = Client::execute(url: '/', headers: ['x-action' => 'requestUrl', 'host' => 'myapp.com:443', 'x-forwarded-proto' => 'https']);
        self::assertEquals(200, $response['code']);
        $body = \json_decode($response['body'], true);
        self::assertEquals('myapp.com', $body['host']);
        self::assertEquals(443, $body['port']);
        self::assertEquals('https://myapp.com/', $body['url']);

        $response = Client::execute(url: '/', headers: ['x-action' => 'requestUrl', 'host' => 'myapp.com:80', 'x-forwarded-proto' => 'https']);
        self::assertEquals(200, $response['code']);
        $body = \json_decode($response['body'], true);
        self::assertEquals('myapp.com', $body['host']);
        self::assertEquals(80, $body['port']);
        self::assertEquals('https://myapp.com:80/', $body['url']);

        $response = Client::execute(url: '/', headers: ['x-action' => 'requestUrl', 'host' => 'myapp.com:80', 'x-forwarded-proto' => 'http']);
        self::assertEquals(200, $response['code']);
        $body = \json_decode($response['body'], true);
        self::assertEquals('myapp.com', $body['host']);
        self::assertEquals(80, $body['port']);
        self::assertEquals('http://myapp.com/', $body['url']);
    }

    public function testRequestHeaders(): void
    {
        $response = Client::execute(headers: ['x-action' => 'requestHeaders', 'x-first-header' => 'first-value', 'x-open-runtimes-custom-header' => 'should-be-hidden']);
        self::assertEquals(200, $response['code']);
        self::assertEqualsIgnoringWhitespace('application/json; charset=utf-8', $response['headers']['content-type']);

        $body = \json_decode($response['body'], true);

        self::assertEquals('requestHeaders', $body['x-action']);
        self::assertEquals('first-value', $body['x-first-header']);
        self::assertArrayNotHasKey('x-open-runtimes-custom-header', $body);


        $response = Client::execute(headers: ['x-action' => 'requestHeaders', 'X-UpPeRcAsE-KeY' => 'value']);
        self::assertEquals(200, $response['code']);
        self::assertEqualsIgnoringWhitespace('application/json; charset=utf-8', $response['headers']['content-type']);

        $body = \json_decode($response['body'], true);

        self::assertEquals('requestHeaders', $body['x-action']);
        self::assertEquals('value', $body['x-uppercase-key']);
        self::assertArrayNotHasKey('X-UpPeRcAsE-KeY', $body);
    }

    public function testRequestBodyText(): void
    {
        $body = 'Hello 👋';
        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyText']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyTextAuto']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);

        $response = Client::execute(body: '', headers: ['x-action' => 'requestBodyText']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('', $response['body']);

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyTextAuto', 'content-type' => 'application/xhtml+xml']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);
        self::assertTrue(\mb_check_encoding($response['body'], 'UTF-8'));

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyTextAuto', 'content-type' => 'not-application/json']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);
        self::assertTrue(\mb_check_encoding($response['body'], 'UTF-8'));

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyTextAuto', 'content-type' => 'not-video/mp4']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);
        self::assertTrue(\mb_check_encoding($response['body'], 'UTF-8'));

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyTextAuto', 'content-type' => 'application/octet-stream']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);
        self::assertTrue(\mb_check_encoding($response['body'], 'UTF-8'));

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyTextAuto', 'content-type' => 'audio/mpeg']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);
        self::assertTrue(\mb_check_encoding($response['body'], 'UTF-8'));

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyTextAuto', 'content-type' => 'font/ttf']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);
        self::assertTrue(\mb_check_encoding($response['body'], 'UTF-8'));

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyTextAuto', 'content-type' => 'image/png']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);
        self::assertTrue(\mb_check_encoding($response['body'], 'UTF-8'));

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyTextAuto', 'content-type' => 'video/mp4']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);
        self::assertTrue(\mb_check_encoding($response['body'], 'UTF-8'));
    }

    public function testRequestBodyJson(): void
    {
        $body = '{"key1":"OK 👋","key2":true,"key3":3}';

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyJson', 'content-type' => 'application/json']);
        self::assertEquals(200, $response['code']);

        $body = \json_decode($response['body'], true);
        self::assertEquals('OK 👋', $body['key1']);
        self::assertEquals(true, $body['key2']);
        self::assertEquals(3, $body['key3']);

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyJsonAuto', 'content-type' => 'application/json']);
        self::assertEquals(200, $response['code']);

        $body = \json_decode($response['body'], true);
        self::assertEquals('OK 👋', $body['key1']);
        self::assertEquals(true, $body['key2']);
        self::assertEquals(3, $body['key3']);

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyJsonAuto', 'content-type' => 'ApPlIcAtIoN/JSON']);
        self::assertEquals(200, $response['code']);

        $body = \json_decode($response['body'], true);
        self::assertEquals('OK 👋', $body['key1']);
        self::assertEquals(true, $body['key2']);
        self::assertEquals(3, $body['key3']);

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyJson', 'content-type' => 'text/plain']);
        self::assertEquals(200, $response['code']);

        $body = \json_decode($response['body'], true);
        self::assertEquals('OK 👋', $body['key1']);
        self::assertEquals(true, $body['key2']);
        self::assertEquals(3, $body['key3']);

        $response = Client::execute(body: '', headers: ['x-action' => 'requestBodyJsonAuto', 'content-type' => 'application/json']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('{}', $response['body']);
    }

    public function testRequestBodyBinary(): void
    {
        $body = \hex2bin("0123456789abcdef");

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyBinary', 'content-type' => 'application/octet-stream']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyBinary', 'content-type' => 'text/plain']);
        self::assertEquals(200, $response['code']);
        self::assertEquals($body, $response['body']);

        $body = pack('C*', ...[0,10,255]);

        $response = Client::execute(body: $body, headers: ['x-action' => 'requestBodyBinary', 'content-type' => 'text/plain']);
        self::assertEquals(200, $response['code']);
        $bytes = \unpack('C*byte', $response['body']);
        self::assertCount(3, $bytes);
        self::assertEquals(0, $bytes['byte1']);
        self::assertEquals(10, $bytes['byte2']);
        self::assertEquals(255, $bytes['byte3']);
    }

    public function testEnvVars(): void
    {
        $response = Client::execute(headers: ['x-action' => 'envVars']);
        self::assertEquals(200, $response['code']);
        self::assertEqualsIgnoringWhitespace('application/json; charset=utf-8', $response['headers']['content-type']);

        $body = \json_decode($response['body'], true);

        self::assertEquals('customValue', $body['var']);
        self::assertNull($body['emptyVar']);
    }

    public function testLogs(): void
    {
        $response = Client::execute(headers: ['x-action' => 'logs' ]);
        $logId = $response['headers']['x-open-runtimes-log-id'];
        $logs = Client::getLogs($logId);
        $errors = Client::getErrors($logId);
        self::assertEquals(20, \strlen($logId));
        self::assertEquals(200, $response['code']);
        self::assertEmpty($response['body']);
        self::assertStringContainsString('Debug log', $logs);
        self::assertStringContainsString(42, $logs);
        self::assertStringContainsString(4.2, $logs);
        self::assertStringContainsString('true', \strtolower($logs)); // strlower allows True in Python
        self::assertStringContainsString('Error log', $errors);
        self::assertStringContainsString('Native log', $logs);
        self::assertStringContainsString('Native logs detected.', $logs);
        self::assertStringContainsString('objectKey', $logs);
        self::assertStringContainsString('objectValue', $logs);
        self::assertStringContainsString('arrayValue', $logs);
        self::assertStringContainsString('Log+With+Plus+Symbol', $logs);
        self::assertStringContainsString("\n", $logs);
        self::assertStringContainsString('... Log truncated due to size limit (8000 characters)', $logs);
        self::assertStringContainsString('... Log truncated due to size limit (8000 characters)', $errors);
        self::assertGreaterThanOrEqual(9, \count(\explode("\n", $logs))); // Ensures each logs is on new line
        self::assertGreaterThanOrEqual(1, \count(\explode("\n", $errors))); // Ensures each error is on new line

        $response = Client::execute(headers: ['x-action' => 'logs' ]);
        $logIdSecond = $response['headers']['x-open-runtimes-log-id'];
        self::assertEquals(20, \strlen($logId));
        self::assertNotEquals($logId, $logIdSecond);

        $response = Client::execute(headers: ['x-action' => 'logs', 'x-open-runtimes-logging' => 'disabled', 'x-open-runtimes-log-id' => 'noLogs' ]);
        $logs = Client::getLogs('noLogs');
        $errors = Client::getErrors('noLogs');
        self::assertEmpty($response['headers']['x-open-runtimes-log-id']);
        self::assertEmpty($logs);
        self::assertEmpty($errors);

        $response = Client::execute(headers: ['x-action' => 'logs', 'x-open-runtimes-logging' => 'enabled' ]);
        $logs = Client::getLogs($response['headers']['x-open-runtimes-log-id']);
        $errors = Client::getErrors($response['headers']['x-open-runtimes-log-id']);
        self::assertNotEmpty($response['headers']['x-open-runtimes-log-id']);
        self::assertStringContainsString('Debug log', $logs);
        self::assertStringContainsString('Error log', $errors);

        $response = Client::execute(headers: ['x-action' => 'logs', 'x-open-runtimes-log-id' => 'customLogs' ]);
        $logs = Client::getLogs('customLogs');
        $errors = Client::getErrors('customLogs');
        self::assertEquals('customLogs', $response['headers']['x-open-runtimes-log-id']);
        self::assertStringContainsString('Debug log', $logs);
        self::assertStringContainsString('Error log', $errors);
    }

    public function testLibrary(): void
    {
        $response = Client::execute(headers: ['x-action' => 'library'], body: '5');
        self::assertEquals(200, $response['code']);

        $body = \json_decode($response['body'], true);

        self::assertEquals('163', $body['todo']['userId']);
        self::assertEquals('5', $body['todo']['id']);
        self::assertEquals('Invest in cryptocurrency', $body['todo']['todo']);
        self::assertEquals(false, $body['todo']['completed']);
    }

    public function testInvalidJson(): void
    {
        $response = Client::execute(headers: ['x-action' => 'requestBodyJson', 'content-type' => 'application/json'], body: '{"invaludJson:true}');

        self::assertEquals(500, $response['code']);
        self::assertEquals('', $response['body']);
        self::assertThat(Client::getErrors($response['headers']['x-open-runtimes-log-id']), self::callback(function($value) {
            $value = \strtolower($value);

            // Code=3840 is Swift code for JSON error
            return \str_contains($value, 'json') || \str_contains($value, 'code=3840');
        }), 'Contains refference to JSON validation problem');

        $response = Client::execute(headers: ['x-action' => 'requestBodyJson', 'content-type' => 'application/json'], body: '');

        self::assertEquals(500, $response['code']);

        $response = Client::execute(headers: ['x-action' => 'requestBodyJson', 'content-type' => 'application/json'], body: '{}');
        self::assertEquals(200, $response['code']);
        self::assertEquals('{}', $response['body']);
    }

    public function testTimeout(): void
    {
        $response = Client::execute(headers: ['x-action' => 'timeout', 'x-open-runtimes-timeout' => '1']);
        self::assertEquals(500, $response['code']);
        self::assertEquals('', $response['body']);
        self::assertStringContainsString('Execution timed out.', Client::getErrors($response['headers']['x-open-runtimes-log-id']));
        self::assertStringContainsString('Timeout start.', Client::getLogs($response['headers']['x-open-runtimes-log-id']));
        self::assertStringNotContainsString('Timeout end.', Client::getLogs($response['headers']['x-open-runtimes-log-id']));

        $response = Client::execute(headers: ['x-action' => 'timeout', 'x-open-runtimes-timeout' => '5']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('Successful response.', $response['body']);
        self::assertStringContainsString('Timeout start.', Client::getLogs($response['headers']['x-open-runtimes-log-id']));
        self::assertStringContainsString('Timeout end.', Client::getLogs($response['headers']['x-open-runtimes-log-id']));

        $response = Client::execute(headers: ['x-action' => 'timeout', 'x-open-runtimes-timeout' => 'abcd']);
        self::assertEquals(500, $response['code']);
        self::assertEquals('Header "x-open-runtimes-timeout" must be an integer greater than 0.', $response['body']);
    }

    public function testStreamResponse(): void
    {
        $start = \microtime(true);
        $received = '';
        $arrivals = [];
        $response = Client::execute(headers: ['x-action' => 'streamResponse'], timeout: 10, bodyCallback: function (string $chunk) use (&$received, &$arrivals) {
            $received .= $chunk;
            while (\count($arrivals) < \substr_count($received, "\n")) {
                $arrivals[] = \microtime(true);
            }
        });

        self::assertEquals(201, $response['code']);
        self::assertEquals('yes', $response['headers']['x-stream']);
        self::assertEquals("first\nsecond\nthird\n", $response['body']);
        self::assertStringContainsString('Stream log.', Client::getLogs($response['headers']['x-open-runtimes-log-id']));
        self::assertLessThan(0.5, $arrivals[0] - $start);
        self::assertEqualsWithDelta(1, $arrivals[1] - $arrivals[0], 0.4);
        self::assertEqualsWithDelta(1, $arrivals[2] - $arrivals[1], 0.4);
    }

    public function testStreamException(): void
    {
        $response = Client::execute(headers: ['x-action' => 'streamException'], bodyCallback: fn () => null);

        self::assertEquals(200, $response['code']);
        self::assertEquals("first\n", $response['body']);
        self::assertStringContainsString('Stream failed', Client::getErrors($response['headers']['x-open-runtimes-log-id']));

        // These servers can only end an errored response cleanly
        if (!\in_array($this->runtimeName, ['bun', 'deno', 'swift', 'cpp'])) {
            self::assertNotNull($response['errorNumber']);
        }
    }

    public function testStreamTimeout(): void
    {
        $start = \microtime(true);
        $response = Client::execute(headers: ['x-action' => 'streamTimeout', 'x-open-runtimes-timeout' => '2'], timeout: 15, bodyCallback: fn () => null);

        // The timeout applies until the stream starts; a started stream runs on
        self::assertEquals(200, $response['code']);
        self::assertEquals("first\nsecond\n", $response['body']);
        self::assertGreaterThan(5, \microtime(true) - $start);
        self::assertEquals(0, \substr_count(Client::getErrors($response['headers']['x-open-runtimes-log-id']), 'Execution timed out.'));
    }

    public function testStreamEmpty(): void
    {
        $response = Client::execute(headers: ['x-action' => 'streamEmpty'], bodyCallback: fn () => null);

        self::assertEquals(200, $response['code']);
        self::assertEquals('', $response['body']);
    }

    public function testStreamSingle(): void
    {
        $response = Client::execute(headers: ['x-action' => 'streamSingle'], bodyCallback: fn () => null);

        self::assertEquals("only\n", $response['body']);
    }

    public function testStreamLong(): void
    {
        $expected = '';
        for ($i = 0; $i < 10000; $i++) {
            $expected .= "chunk-{$i}\n";
        }

        $response = Client::execute(headers: ['x-action' => 'streamLong'], timeout: 10, bodyCallback: fn () => null);

        self::assertEquals($expected, $response['body']);
    }

    public function testStreamBinary(): void
    {
        $response = Client::execute(headers: ['x-action' => 'streamBinary'], bodyCallback: fn () => null);

        self::assertEquals(\implode('', \array_map('chr', \range(0, 255))), $response['body']);
    }

    public function testStreamJson(): void
    {
        $response = Client::execute(headers: ['x-action' => 'streamJson'], bodyCallback: fn () => null);

        self::assertStringStartsWith('application/x-ndjson', $response['headers']['content-type']);
        self::assertEquals("{\"n\":1}\n{\"n\":2}\n{\"n\":3}\n", $response['body']);
    }

    public function testStreamErrorStart(): void
    {
        $response = Client::execute(headers: ['x-action' => 'streamErrorStart'], bodyCallback: fn () => null);

        self::assertEquals(500, $response['code']);
        self::assertEquals('', $response['body']);
        self::assertStringContainsString('Stream failed early', Client::getErrors($response['headers']['x-open-runtimes-log-id']));
    }

    public function testDeprecatedMethods(): void
    {
        $response = Client::execute(body: 'Hello', headers: ['x-action' => 'deprecatedMethods']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('Hello', $response['body']);

        $response = Client::execute(body: '{"hello":"world"}', headers: ['x-action' => 'deprecatedMethods', 'content-type' => 'application/json']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('{"hello":"world"}', $response['body']);

        $response = Client::execute(body: '{"hello":"world"}', headers: ['x-action' => 'deprecatedMethods', 'content-type' => 'application/unknown']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('{"hello":"world"}', $response['body']);
    }

    public function testDeprecatedMethodsUntypedBody(): void
    {
        $response = Client::execute(body: 'Hello', headers: ['x-action' => 'deprecatedMethodsUntypedBody']);
        self::assertEquals(200, $response['code']);
        self::assertIsString($response['body']);
        self::assertEquals('50', $response['body']);
    }

    public function testDeprecatedMethodsBytesBody(): void
    {
        $response = Client::execute(body: 'Hello', headers: ['x-action' => 'deprecatedMethodsBytesBody']);

        self::assertEquals(200, $response['code']);
        self::assertIsString($response['body']);
        self::assertStringStartsWith('image/png', $response['headers']['content-type']);
        self::assertEquals('2a8fdeea08e939e9a7c05653544a1374', \md5($response['body']));
    }

    public function testBinaryResponse(): void
    {
        $response = Client::execute(body: '', headers: ['x-action' => 'binaryResponse1']);
        self::assertEquals(200, $response['code']);
        $bytes = \unpack('C*byte', $response['body']);
        self::assertCount(3, $bytes);
        self::assertEquals(0, $bytes['byte1']);
        self::assertEquals(10, $bytes['byte2']);
        self::assertEquals(255, $bytes['byte3']);

        $response = Client::execute(body: '', headers: ['x-action' => 'binaryResponse2']);
        self::assertEquals(200, $response['code']);
        $bytes = \unpack('C*byte', $response['body']);
        self::assertCount(3, $bytes);
        self::assertEquals(0, $bytes['byte1']);
        self::assertEquals(20, $bytes['byte2']);
        self::assertEquals(255, $bytes['byte3']);

        $response = Client::execute(body: '', headers: ['x-action' => 'binaryResponse3']);
        self::assertEquals(200, $response['code']);
        $bytes = \unpack('C*byte', $response['body']);
        self::assertCount(3, $bytes);
        self::assertEquals(0, $bytes['byte1']);
        self::assertEquals(30, $bytes['byte2']);
        self::assertEquals(255, $bytes['byte3']);


        $response = Client::execute(body: '', headers: ['x-action' => 'binaryResponse4']);
        self::assertEquals(200, $response['code']);
        $bytes = \unpack('C*byte', $response['body']);
        self::assertCount(3, $bytes);
        self::assertEquals(0, $bytes['byte1']);
        self::assertEquals(40, $bytes['byte2']);
        self::assertEquals(255, $bytes['byte3']);

        $response = Client::execute(body: '', headers: ['x-action' => 'binaryResponse5']);
        self::assertEquals(200, $response['code']);
        $bytes = \unpack('C*byte', $response['body']);
        self::assertCount(3, $bytes);
        self::assertEquals(0, $bytes['byte1']);
        self::assertEquals(50, $bytes['byte2']);
        self::assertEquals(255, $bytes['byte3']);
    }

    public function testBinaryResponseLarge(): void
    {
        $body = \file_get_contents(__DIR__.'/resources/large-file-17mb.zip');
        $md5 = \md5($body);
        $base64 = \base64_encode($body);

        $response = Client::execute(body: $body, headers: ['x-action' => 'binaryResponseLarge'], method: "PUT");
        self::assertEquals(200, $response['code']);
        $this->assertThat(
            $response['body'],
            $this->logicalOr(
                $this->equalTo($md5),
                $this->equalTo($base64),
            ),
        );
        self::assertEquals('PUT', $response['headers']['x-method']);

        $response = Client::execute(body: $body, headers: ['x-action' => 'binaryResponseLarge'], method: "POST");
        self::assertEquals(200, $response['code']);
        $this->assertThat(
            $response['body'],
            $this->logicalOr(
                $this->equalTo($md5),
                $this->equalTo($base64),
            ),
        );
        self::assertEquals('POST', $response['headers']['x-method']);

        $body = \file_get_contents(__DIR__.'/resources/large-file-23mb.zip');
        $md5 = \md5($body);

        $response = Client::execute(body: $body, headers: ['x-action' => 'binaryResponseLarge'], method: "PUT");
        $this->assertThat(
            $response['code'],
            $this->logicalOr(
                // Only allow 413 if status code becomes important; also ensure body and logs if only one code is used
                $this->equalTo(500),
                $this->equalTo(413),
            ),
        );

        $response = Client::execute(body: $body, headers: ['x-action' => 'binaryResponseLarge'], method: "POST");
        $this->assertThat(
            $response['code'],
            $this->logicalOr(
                // Only allow 413 if status code becomes important; also ensure body and logs if only one code is used
                $this->equalTo(500),
                $this->equalTo(413),
            ),
        );

        // Ensure empty bodies remain functional
        $response = Client::execute(headers: ['x-action' => 'plaintextResponse', 'content-length' => '0'], method: 'GET', body: NULL);
        self::assertEquals(200, $response['code']);

        $response = Client::execute(headers: ['x-action' => 'plaintextResponse', 'content-length' => ''], method: 'GET', body: NULL);
        self::assertEquals(200, $response['code']);

        $response = Client::execute(headers: ['x-action' => 'plaintextResponse', 'content-length' => NULL], method: 'GET', body: NULL);
        self::assertEquals(200, $response['code']);

        $response = Client::execute(headers: ['x-action' => 'plaintextResponse'], method: 'GET', body: NULL);
        self::assertEquals(200, $response['code']);
    }

    function testEnforcedHeaders(): void
    {
        $response = Client::execute(headers: ['x-action' => 'enforcedHeaders'], method: "POST");
        self::assertEquals(200, $response['code']);
        self::assertNotEmpty($response['body']);

        $body = \json_decode($response['body'], true);
        self::assertEquals("value", $body['x-custom']);
        self::assertEquals("Value2", $body['x-custom-uppercase']);
        self::assertEquals("248", $body['x-open-runtimes-custom']);

        $response = Client::execute(headers: ['x-action' => 'enforcedHeaders', 'x-custom' => 'IS_IGNORED', 'x-custom-uppercase' => 'IS_IGNORED', 'x-open-runtimes-custom' => 'IS_IGNORED'], method: "POST");
        self::assertEquals(200, $response['code']);
        self::assertNotEmpty($response['body']);

        $body = \json_decode($response['body'], true);
        self::assertEquals("value", $body['x-custom']);
        self::assertEquals("Value2", $body['x-custom-uppercase']);
        self::assertEquals("248", $body['x-open-runtimes-custom']);

        $response = Client::execute(headers: ['x-action' => 'enforcedHeaders', 'X-CUSTOM-UPPERCASE' => 'IS_IGNORED'], method: "POST");
        self::assertEquals(200, $response['code']);
        self::assertNotEmpty($response['body']);

        $body = \json_decode($response['body'], true);
        self::assertEquals("value", $body['x-custom']);
        self::assertEquals("Value2", $body['x-custom-uppercase']);
        self::assertEquals("248", $body['x-open-runtimes-custom']);
    }

    function testStartLogs(): void
    {
        $response = Client::execute(headers: ['x-action' => 'plaintextResponse']);
        self::assertEquals(200, $response['code']);

        $msg = "HTTP server successfully started!";
        $response = \shell_exec('docker logs open-runtimes-test-serve');
        self::assertStringContainsString($msg, $response);
    }

    /**
     * The start message feeds the `startup` timing, so it must come once the
     * server accepts connections. Probes port 3000 the moment it is printed.
     */
    protected function assertStartMessageAfterListen(): void
    {
        $image = \trim(\shell_exec("docker inspect --format='{{.Image}}' open-runtimes-test-serve") ?? '');
        self::assertNotEmpty($image);
        $container = 'open-runtimes-test-start-message';
        $probe = 'bash helpers/server.sh 2>&1 | while IFS= read -r line; do echo "$line"; case "$line" in *"HTTP server successfully started"*) if (exec 3<>/dev/tcp/127.0.0.1/3000) 2>/dev/null; then echo START_PORT_OPEN; else echo START_PORT_CLOSED; fi ;; esac; done';
        try {
            \exec('docker create --name ' . \escapeshellarg($container)
                . ' --entrypoint bash -e OPEN_RUNTIMES_CODE_PATH=/mnt/function -e OPEN_RUNTIMES_SECRET=test-secret-key '
                . \escapeshellarg($image) . ' -c '
                . \escapeshellarg('mkdir -p /mnt/telemetry && exec bash helpers/start.sh ' . \escapeshellarg($probe)) . ' 2>&1', $output, $code);
            self::assertSame(0, $code, \implode("\n", $output));
            \exec('docker cp open-runtimes-test-serve:/usr/local/server/src/function - | docker cp - ' . \escapeshellarg($container . ':/mnt')
                . ' && docker start ' . \escapeshellarg($container) . ' 2>&1', $output, $code);
            self::assertSame(0, $code, \implode("\n", $output));

            $logs = '';
            for ($attempt = 0; $attempt < 60; $attempt++) {
                $logs = \shell_exec('docker logs ' . \escapeshellarg($container) . ' 2>&1') ?? '';
                if (\str_contains($logs, 'START_PORT_')) {
                    break;
                }
                \sleep(1);
            }
            self::assertStringContainsString('START_PORT_OPEN', $logs, $logs);
        } finally {
            \shell_exec('docker rm -f ' . \escapeshellarg($container) . ' 2>&1');
        }
    }

    /**
     * The JIT default comes from hooks/server.sh, which skips it when
     * JAVA_TOOL_OPTIONS sets a Tiered option.
     */
    protected function assertJitDefault(): void
    {
        $command = fn (string $container): string => (string) \shell_exec('docker exec ' . \escapeshellarg($container)
            . ' sh -c ' . \escapeshellarg('for p in /proc/[0-9]*; do tr "\\0" " " < "$p/cmdline"; echo; done 2>/dev/null | grep -- "^java .*-jar src/function"'));

        self::assertStringContainsString('-XX:TieredStopAtLevel=1 -jar', $command('open-runtimes-test-serve'));

        $image = \trim(\shell_exec("docker inspect --format='{{.Image}}' open-runtimes-test-serve") ?? '');
        self::assertNotEmpty($image);
        $container = 'open-runtimes-test-jit';
        foreach (['-XX:TieredStopAtLevel=4' => false, '-Dapp.mode=Tiered' => true] as $options => $default) {
            try {
                \exec('docker create --name ' . \escapeshellarg($container)
                    . ' --entrypoint bash -e OPEN_RUNTIMES_CODE_PATH=/mnt/function -e OPEN_RUNTIMES_SECRET=test-secret-key -e ' . \escapeshellarg('JAVA_TOOL_OPTIONS=' . $options) . ' '
                    . \escapeshellarg($image) . ' -c '
                    . \escapeshellarg('mkdir -p /mnt/telemetry && exec bash helpers/start.sh "bash helpers/server.sh"') . ' 2>&1', $output, $code);
                self::assertSame(0, $code, \implode("\n", $output));
                \exec('docker cp open-runtimes-test-serve:/usr/local/server/src/function - | docker cp - ' . \escapeshellarg($container . ':/mnt')
                    . ' && docker start ' . \escapeshellarg($container) . ' 2>&1', $output, $code);
                self::assertSame(0, $code, \implode("\n", $output));

                $running = '';
                for ($attempt = 0; $attempt < 60 && $running === ''; $attempt++) {
                    \sleep(1);
                    $running = \trim($command($container));
                }
                self::assertNotSame('', $running, 'Server did not start with ' . $options);
                if ($default) {
                    self::assertStringContainsString('-XX:TieredStopAtLevel=1', $running, $options);
                } else {
                    self::assertStringNotContainsString('-XX:TieredStopAtLevel=1', $running, $options);
                }
            } finally {
                \shell_exec('docker rm -f ' . \escapeshellarg($container) . ' 2>&1');
            }
        }
    }

    function testSystemCommands(): void
    {
        $response = Client::execute(headers: ['x-action' => 'plaintextResponse']);
        self::assertEquals(200, $response['code']);

        // script from Linux utils to allow log watching
        $response = \shell_exec('docker exec open-runtimes-test-serve sh -c "script --help"');
        self::assertStringContainsString("Usage", $response);
    }

    function assertEqualsIgnoringWhitespace($expected, $actual, $message = '') {
        $expected = preg_replace('/\s+/', '', $expected);
        $actual = preg_replace('/\s+/', '', $actual);
        self::assertEquals($expected, $actual, $message);
    }

    public function testSpreadOperatorLogs(): void
    {
        $response = Client::execute(body: '', headers: ['x-action' => 'spreadOperatorLogs']);

        self::assertEquals(200, $response['code']);
        self::assertEquals('OK', $response['body']);
        self::assertStringContainsString('engine:', Client::getLogs($response['headers']['x-open-runtimes-log-id']));
        self::assertStringContainsString('open-runtimes', Client::getLogs($response['headers']['x-open-runtimes-log-id']));
        self::assertStringContainsString(' ', Client::getLogs($response['headers']['x-open-runtimes-log-id']));
        $spaceOccurances = \substr_count(Client::getLogs($response['headers']['x-open-runtimes-log-id']), ' ');
        self::assertEquals(1, $spaceOccurances);
        self::assertStringContainsString('engine:', Client::getErrors($response['headers']['x-open-runtimes-log-id']));
        self::assertStringContainsString('open-runtimes', Client::getErrors($response['headers']['x-open-runtimes-log-id']));
        self::assertStringContainsString(' ', Client::getErrors($response['headers']['x-open-runtimes-log-id']));
        $spaceOccurances = \substr_count(Client::getErrors($response['headers']['x-open-runtimes-log-id']), ' ');
        self::assertEquals(1, $spaceOccurances);
    }

    public function testNoExportEntrypoint(): void
    {
        // Check if this container exists (only for runtimes with test files)
        Client::$host = 'open-runtimes-test-serve-no-export';
        $response = Client::execute(timeout: 2);

        if ($response['code'] === 0) {
            // Container doesn't exist, skip test
            Client::$host = 'open-runtimes-test-serve';
            $this->markTestSkipped('No-export entrypoint container not available for this runtime');
            return;
        }

        // Container exists, test the response
        self::assertEquals(503, $response['code']);
        self::assertEmpty($response['body']);

        $errors = Client::getErrors($response['headers']['x-open-runtimes-log-id'] ?? 'dev');
        self::assertNotEmpty($errors, 'Should contain error logs');

        Client::$host = 'open-runtimes-test-serve';
    }

    public function testDevLogFiles(): void
    {
        Client::$host = 'open-runtimes-test-serve-secondary';

        // Cleanup
        $response = \shell_exec('rm -rf /tmp/logs/dev_logs.log && echo $?');
        self::assertStringEndsWith("0\n", $response); // Exit code 0 means success
        $response = \shell_exec('rm -rf /tmp/logs/dev_errors.log && echo $?');
        self::assertStringEndsWith("0\n", $response); // Exit code 0 means success

        $response = Client::execute(headers: ['x-action' => 'logs', 'x-open-runtimes-logging' => 'disabled' ]);
        $logs = Client::getLogs('dev');
        $errors = Client::getErrors('dev');
        self::assertEmpty($response['headers']['x-open-runtimes-log-id']);
        self::assertEmpty($logs);
        self::assertEmpty($errors);

        $response = Client::execute(headers: ['x-action' => 'logs', 'x-open-runtimes-logging' => 'enabled' ]);
        $logs = Client::getLogs('dev');
        $errors = Client::getErrors('dev');
        self::assertEquals('dev', $response['headers']['x-open-runtimes-log-id']);
        self::assertStringContainsString('Debug log', $logs);
        self::assertStringContainsString('Error log', $errors);

        $response = Client::execute(headers: ['x-action' => 'logs', 'x-open-runtimes-logging' => 'enabled', 'x-open-runtimes-log-id' => 'myLog' ]);
        $logs = Client::getLogs('myLog');
        $errors = Client::getErrors('myLog');
        self::assertEquals('myLog', $response['headers']['x-open-runtimes-log-id']);
        self::assertStringContainsString('Debug log', $logs);
        self::assertStringContainsString('Error log', $errors);

        Client::$host = 'open-runtimes-test-serve';
    }
    
    public function testRawRequest(): void
    {
        $response = Client::execute(body: 'Hello raw 👋', url: '/raw-path', headers: ['x-action' => 'rawRequest', 'x-open-runtimes-custom-header' => 'passed-through']);
        self::assertEquals(200, $response['code'], $response['body'] . PHP_EOL . Client::getErrors($response['headers']['x-open-runtimes-log-id'] ?? ''));
        $body = \json_decode($response['body'], true);
        self::assertEquals('POST', $body['method']);
        self::assertEquals('/raw-path', $body['path']);
        self::assertEquals('Hello raw 👋', $body['bodyText']);
        // Unlike context.req.headers, the raw request keeps the x-open-runtimes-* control headers
        self::assertEquals('passed-through', $body['controlHeader']);
    }

    public function testSetCookie(): void
    {   
        $response = Client::execute(headers: ['x-action' => 'setCookie']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('cookie=value; path=/', $response['headers']['set-cookie'][0]);
        self::assertEquals('cookie2=value2; path=/', $response['headers']['set-cookie'][1]);
        self::assertEquals('some-value', $response['headers']['some-header']);
        
        $response = Client::execute(headers: ['x-action' => 'setCookie2']);
        self::assertEquals(200, $response['code']);
        self::assertEquals('cookie=value; path=/', $response['headers']['set-cookie'][0]);
        self::assertEquals('cookie2=value2; path=/', $response['headers']['set-cookie'][1]);
        self::assertEquals('some-value', $response['headers']['some-header']);
    }
}
