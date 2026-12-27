<?php

namespace Tests\Serverless;

use Tests\Serverless;

class Bun extends Serverless
{
    use NativeLogs;
    use NativeResponse;
    use RawRequest;
}
