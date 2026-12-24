<?php

namespace app\controller;

use kuiper\di\attribute\Controller;
use kuiper\web\AbstractController;
use kuiper\web\attribute\GetMapping;
use kuiper\web\attribute\PostMapping;

require_once dirname(__DIR__, 2) . '/Contract.php';

#[Controller]
class IndexController extends AbstractController
{
    private function respond(string $route, ?string $id = null): void
    {
        [$status, $headers, $body] = \Contract::psrResult($this->getRequest(), $route, $id);
        $response = $this->getResponse()->withStatus($status);
        foreach ($headers as $key => $value) $response = $response->withHeader($key, $value);
        $response->getBody()->write($body);
    }

    #[GetMapping("/")]
    public function index(): void
    {
        $this->respond('empty');
    }

    #[GetMapping("/user/{id}")]
    public function user(string $id): void
    {
        $this->respond('user', $id);
    }

    #[PostMapping("/user")]
    public function create(): void
    {
        $this->respond('empty');
    }

    #[GetMapping("/serialization")]
    public function serialize(): void
    {
        $this->respond('serialize');
    }

    #[PostMapping("/deserialization")]
    public function deserialize(): void
    {
        $this->respond('deserialize');
    }

    #[PostMapping("/upload")]
    public function upload(): void
    {
        $this->respond('upload');
    }
}
