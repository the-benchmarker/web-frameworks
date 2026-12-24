<?php

declare(strict_types=1);

namespace App\Controller;

use Psr\Http\Message\ResponseFactoryInterface;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Sunrise\Http\Router\Annotation\GetRoute;
use Sunrise\Http\Router\Annotation\PostRoute;

require_once dirname(__DIR__, 2) . '/Contract.php';

final readonly class BenchmarkController
{
    public function __construct(private ResponseFactoryInterface $responseFactory) {}

    private function respond(ServerRequestInterface $request, string $route, ?string $id = null): ResponseInterface
    {
        return \Contract::psr($request, $this->responseFactory->createResponse(), $route, $id);
    }

    #[GetRoute('index', '/')]
    public function index(ServerRequestInterface $request): ResponseInterface
    {
        return $this->respond($request, 'empty');
    }

    #[GetRoute('user', '/user/{id}')]
    public function user(ServerRequestInterface $request): ResponseInterface
    {
        return $this->respond($request, 'user', $request->getAttribute('id'));
    }

    #[PostRoute('create', '/user')]
    public function create(ServerRequestInterface $request): ResponseInterface
    {
        return $this->respond($request, 'empty');
    }

    #[GetRoute('serialize', '/serialization')]
    public function serialize(ServerRequestInterface $request): ResponseInterface
    {
        return $this->respond($request, 'serialize');
    }

    #[PostRoute('deserialize', '/deserialization')]
    public function deserialize(ServerRequestInterface $request): ResponseInterface
    {
        return $this->respond($request, 'deserialize');
    }

    #[PostRoute('upload', '/upload')]
    public function upload(ServerRequestInterface $request): ResponseInterface
    {
        return $this->respond($request, 'upload');
    }
}
