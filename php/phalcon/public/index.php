<?php

use Phalcon\Mvc\Micro;

require_once __DIR__ . '/../Contract.php';
$app = new Micro();

$app->get('/', function () use ($app) {
    [$status, $headers, $body] = Contract::handle('empty', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = $app->response;
    $response->setStatusCode($status);
    foreach ($headers as $key => $value) $response->setHeader($key, $value);
    $response->setContent($body);
    return $response;
});

$app->get('/user/{id}', function ($id) use ($app) {
    [$status, $headers, $body] = Contract::handle('user', $id, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = $app->response;
    $response->setStatusCode($status);
    foreach ($headers as $key => $value) $response->setHeader($key, $value);
    $response->setContent($body);
    return $response;
});

$app->post('/user', function () use ($app) {
    [$status, $headers, $body] = Contract::handle('empty', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = $app->response;
    $response->setStatusCode($status);
    foreach ($headers as $key => $value) $response->setHeader($key, $value);
    $response->setContent($body);
    return $response;
});

$app->get('/serialization', function () use ($app) {
    [$status, $headers, $body] = Contract::handle('serialize', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = $app->response;
    $response->setStatusCode($status);
    foreach ($headers as $key => $value) $response->setHeader($key, $value);
    $response->setContent($body);
    return $response;
});

$app->post('/deserialization', function () use ($app) {
    [$status, $headers, $body] = Contract::handle('deserialize', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = $app->response;
    $response->setStatusCode($status);
    foreach ($headers as $key => $value) $response->setHeader($key, $value);
    $response->setContent($body);
    return $response;
});

$app->post('/upload', function () use ($app) {
    [$status, $headers, $body] = Contract::handle('upload', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = $app->response;
    $response->setStatusCode($status);
    foreach ($headers as $key => $value) $response->setHeader($key, $value);
    $response->setContent($body);
    return $response;
});

$app->handle($_SERVER['REQUEST_URI']);
