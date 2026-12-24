<?php

declare(strict_types=1);

namespace App\Endpoint\Web;

use Psr\Http\Message\ResponseFactoryInterface;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Spiral\Router\Annotation\Route;

require_once dirname(__DIR__, 4) . '/Contract.php';

final class HomeController
{
    private function respond(ServerRequestInterface $request, ResponseFactoryInterface $factory, string $route, ?string $id = null): ResponseInterface
    {
        return \Contract::psr($request, $factory->createResponse(), $route, $id);
    }

    #[Route(route: '/', name: 'index', methods: 'GET')]
    public function index(ServerRequestInterface $request, ResponseFactoryInterface $factory): ResponseInterface
    {
        return $this->respond($request, $factory, 'empty');
    }

    #[Route(route: '/user/{id}', name: 'user', methods: 'GET')]
    public function user(ServerRequestInterface $request, ResponseFactoryInterface $factory, string $id): ResponseInterface
    {
        return $this->respond($request, $factory, 'user', $id);
    }

    #[Route(route: '/user', name: 'create', methods: 'POST')]
    public function create(ServerRequestInterface $request, ResponseFactoryInterface $factory): ResponseInterface
    {
        return $this->respond($request, $factory, 'empty');
    }

    #[Route(route: '/serialization', name: 'serialize', methods: 'GET')]
    public function serialize(ServerRequestInterface $request, ResponseFactoryInterface $factory): ResponseInterface
    {
        return $this->respond($request, $factory, 'serialize');
    }

    #[Route(route: '/deserialization', name: 'deserialize', methods: 'POST')]
    public function deserialize(ServerRequestInterface $request, ResponseFactoryInterface $factory): ResponseInterface
    {
        return $this->respond($request, $factory, 'deserialize');
    }

    #[Route(route: '/upload', name: 'upload', methods: 'POST')]
    public function upload(ServerRequestInterface $request, ResponseFactoryInterface $factory): ResponseInterface
    {
        return $this->respond($request, $factory, 'upload');
    }
}
