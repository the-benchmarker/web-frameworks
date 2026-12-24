<?php

require __DIR__ . '/../vendor/fastsitephp/fastsitephp/src/Application.php';
require __DIR__ . '/../vendor/fastsitephp/fastsitephp/src/Route.php';
require_once __DIR__ . '/../Contract.php';

$app = new \FastSitePHP\Application();
$app->setup('UTC');

$app->get('/', function () {
    Contract::emit('empty');
});

$app->get('/user/:id', function ($id) {
    Contract::emit('user', rawurldecode($id));
});

$app->post('/user', function () {
    Contract::emit('empty');
});

$app->get('/serialization', function () {
    Contract::emit('serialize');
});

$app->post('/deserialization', function () {
    Contract::emit('deserialize');
});

$app->post('/upload', function () {
    Contract::emit('upload');
});

$app->run();
