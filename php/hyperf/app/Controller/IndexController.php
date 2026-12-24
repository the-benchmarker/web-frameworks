<?php

declare(strict_types=1);

namespace App\Controller;

use Hyperf\Context\Context;
use Hyperf\HttpServer\Contract\ResponseInterface as ResponseFactory;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;

require_once dirname(__DIR__, 2) . '/Contract.php';

class IndexController
{
    private function respond(ResponseFactory $factory, string $route, ?string $id = null): ResponseInterface
    {
        $request = Context::get(ServerRequestInterface::class);
        [$status, $headers, $body] = \Contract::psrResult($request, $route, $id);
        $response = $factory->raw($body)->withStatus($status);
        foreach ($headers as $key => $value) $response = $response->withHeader($key, $value);
        return $response;
    }

    public function index(ResponseFactory $factory): ResponseInterface
    {
        return $this->respond($factory, 'empty');
    }

    public function user(ResponseFactory $factory, string $id): ResponseInterface
    {
        return $this->respond($factory, 'user', $id);
    }

    public function create(ResponseFactory $factory): ResponseInterface
    {
        return $this->respond($factory, 'empty');
    }

    public function serialize(ResponseFactory $factory): ResponseInterface
    {
        return $this->respond($factory, 'serialize');
    }

    public function deserialize(ResponseFactory $factory): ResponseInterface
    {
        return $this->respond($factory, 'deserialize');
    }

    public function upload(ResponseFactory $factory): ResponseInterface
    {
        return $this->respond($factory, 'upload');
    }
}
