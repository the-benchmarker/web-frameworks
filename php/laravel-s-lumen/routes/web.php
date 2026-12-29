<?php

/** @var \Laravel\Lumen\Routing\Router $router */

$router->get('/', fn (): string => '');
$router->get('/user/{id}', fn (string $id): string => $id);
$router->post('/user', fn (): string => '');
