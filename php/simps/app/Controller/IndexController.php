<?php

declare(strict_types=1);

namespace App\Controller;

require_once dirname(__DIR__, 2) . '/Contract.php';

class IndexController
{
    private function respond($request, $response, string $route, ?string $id = null): void
    {
        [$status, $headers, $body] = \Contract::handle(
            $route, $id, $request->server['query_string'] ?? '', $request->header['content-type'] ?? '',
            fn () => $request->rawContent(), fn () => \Contract::uploaded($request->files['file'] ?? null)
        );
        $response->status($status);
        foreach ($headers as $key => $value) $response->header($key, $value);
        $response->end($body);
    }

    public function empty($request, $response, $vars = []): void
    {
        $this->respond($request, $response, 'empty');
    }

    public function user($request, $response, $vars = []): void
    {
        $this->respond($request, $response, 'user', $vars['id']);
    }

    public function serialize($request, $response, $vars = []): void
    {
        $this->respond($request, $response, 'serialize');
    }

    public function deserialize($request, $response, $vars = []): void
    {
        $this->respond($request, $response, 'deserialize');
    }

    public function upload($request, $response, $vars = []): void
    {
        $this->respond($request, $response, 'upload');
    }
}
