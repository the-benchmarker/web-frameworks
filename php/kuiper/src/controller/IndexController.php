<?php

namespace app\controller;

use kuiper\web\attribute\Controller;
use kuiper\web\controller\AbstractController;
use kuiper\web\attribute\GetMapping;
use kuiper\web\attribute\PostMapping;

#[Controller]
class IndexController extends AbstractController
{
    #[GetMapping("/")]
    public function index(): void
    {
    }

    #[GetMapping("/user/{id:\d+}")]
    public function userGet(int $id): void
    {
        $this->getResponse()->getBody()->write((string) $id);
    }

    #[PostMapping("/user")]
    public function userCreate(): void
    {
    }
}
