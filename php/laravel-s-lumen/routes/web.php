<?php

/** @var \Laravel\Lumen\Routing\Router $router */

$router->get('/', fn () => '');
$router->get('/user/{id}', fn (string $id) => $id);
$router->post('/user', fn () => '');
