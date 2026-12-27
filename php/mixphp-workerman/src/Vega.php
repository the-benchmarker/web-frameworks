<?php

namespace App;

use App\Controller\Benchmark;
use Mix\Vega\Engine;

class Vega
{
    /**
     * @return Engine
     */
    public static function new(): Engine
    {
        $vega = new Engine();
        $vega->mode(Engine::FAST_MODE);
        $benchmark = new Benchmark();
        $vega->handle('/', [$benchmark, 'index'])->methods('GET');
        $vega->handle('/user', [$benchmark, 'create'])->methods('POST');
        $vega->handle('/user/{id}', [$benchmark, 'get'])->methods('GET');
        $vega->handle('/serialization', [$benchmark, 'serialization'])->methods('GET');
        $vega->handle('/deserialization', [$benchmark, 'deserialization'])->methods('POST');
        $vega->handle('/upload', [$benchmark, 'upload'])->methods('POST');
        return $vega;
    }

}
