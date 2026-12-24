<?php

namespace App;

use App\Controller\Benchmark;
use Mix\Vega\Engine;

class Vega
{
    public static function new(): Engine
    {
        $vega = new Engine();
        $benchmark = new Benchmark();
        $vega->handle('/', [$benchmark, 'index'])->methods('GET');
        $vega->handle('/user/{id}', [$benchmark, 'user'])->methods('GET');
        $vega->handle('/user', [$benchmark, 'create'])->methods('POST');
        $vega->handle('/serialization', [$benchmark, 'serialize'])->methods('GET');
        $vega->handle('/deserialization', [$benchmark, 'deserialize'])->methods('POST');
        $vega->handle('/upload', [$benchmark, 'upload'])->methods('POST');
        return $vega;
    }
}
