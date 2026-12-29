<?php

use App\Http\Controllers\BenchmarkController;

/** @var \App\Router $router */

$router->get('/', [
    'as' => 'index',
    'uses' => [BenchmarkController::class, 'index'],
    'static' => true,
]);

$router->get('/user/{id}', [
    'as' => 'user',
    'uses' => [BenchmarkController::class, 'user'],
    'static' => true,
]);

$router->post('/user', [
    'as' => 'user.create',
    'uses' => [BenchmarkController::class, 'createUser'],
    'static' => true,
]);

$router->get('/serialization', [
    'as' => 'serialization',
    'uses' => [BenchmarkController::class, 'serialization'],
    'static' => true,
]);

$router->post('/deserialization', [
    'as' => 'deserialization',
    'uses' => [BenchmarkController::class, 'deserialization'],
    'static' => true,
]);

$router->post('/upload', [
    'as' => 'upload',
    'uses' => [BenchmarkController::class, 'upload'],
    'static' => true,
]);
