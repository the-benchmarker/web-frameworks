<?php

namespace App\Controller;

use Mix\Vega\Context;

require_once dirname(__DIR__, 2) . '/Contract.php';

class Benchmark
{
    private function respond(Context $ctx, string $route): void
    {
        [$status, $headers, $body] = \Contract::psrResult($ctx->request, $route, $route === 'user' ? $ctx->param('id') : null);
        foreach ($headers as $key => $value) $ctx->setHeader($key, $value);
        $ctx->string($status, '%s', $body);
    }

    public function index(Context $ctx): void
    {
        $this->respond($ctx, 'empty');
    }

    public function user(Context $ctx): void
    {
        $this->respond($ctx, 'user');
    }

    public function create(Context $ctx): void
    {
        $this->respond($ctx, 'empty');
    }

    public function serialize(Context $ctx): void
    {
        $this->respond($ctx, 'serialize');
    }

    public function deserialize(Context $ctx): void
    {
        $this->respond($ctx, 'deserialize');
    }

    public function upload(Context $ctx): void
    {
        $this->respond($ctx, 'upload');
    }
}
