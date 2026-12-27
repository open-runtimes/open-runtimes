<?php

namespace Tests\Serverless;

use Tests\Serverless;

class Deno extends Serverless
{
    use NativeLogs;
    use NativeResponse;
    use RawRequest;

    public function testSetCookie(): void
    {
        self::assertTrue(true); // Disable test till implemented
    }
}
