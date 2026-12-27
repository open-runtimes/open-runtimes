<?php

namespace Tests\Serverless;

use Tests\Client;

/**
 * Shared test for runtimes that override the global console while a function
 * runs. Used by the JavaScript runtimes (Node.js, Bun, Deno).
 */
trait NativeLogs
{
    public function overlappingExecutions(): array
    {
        return [
            'first one ends last' => ['first'],
            'second one ends last' => ['second'],
        ];
    }

    /** @dataProvider overlappingExecutions */
    public function testNativeLogsOverlap(string $last): void
    {
        $request = ['headers' => ['x-action' => 'nativeLogsOverlap', 'x-last' => $last]];
        $responses = \array_column(Client::executeConcurrent([$request, $request]), null, 'body');

        self::assertStringContainsString('Late log', Client::getLogs($responses[$last]['headers']['x-open-runtimes-log-id']));
    }

    public function testNativeLogsRestored(): void
    {
        // With logging disabled, a function sees the console as the last execution left it
        $headers = ['x-action' => 'nativeLogsName', 'x-open-runtimes-logging' => 'disabled'];
        $before = Client::execute(headers: $headers);
        Client::execute(headers: ['x-action' => 'plaintextResponse']);
        $after = Client::execute(headers: $headers);

        self::assertNotEmpty($before['body']);
        self::assertEquals($before['body'], $after['body']);
    }
}
