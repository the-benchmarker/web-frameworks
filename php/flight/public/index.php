<?php

require __DIR__ . '/../vendor/autoload.php';
require_once __DIR__ . '/../Contract.php';

Flight::route('GET /', function () {
    [$status, $headers, $body] = Contract::handle('empty', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = Flight::response();
    $response->status($status);
    foreach ($headers as $key => $value) $response->header($key, $value);
    $response->write($body);
});
Flight::route('GET /user/@id', function ($id) {
    [$status, $headers, $body] = Contract::handle('user', $id, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = Flight::response();
    $response->status($status);
    foreach ($headers as $key => $value) $response->header($key, $value);
    $response->write($body);
});
Flight::route('POST /user', function () {
    [$status, $headers, $body] = Contract::handle('empty', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = Flight::response();
    $response->status($status);
    foreach ($headers as $key => $value) $response->header($key, $value);
    $response->write($body);
});
Flight::route('GET /serialization', function () {
    [$status, $headers, $body] = Contract::handle('serialize', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = Flight::response();
    $response->status($status);
    foreach ($headers as $key => $value) $response->header($key, $value);
    $response->write($body);
});
Flight::route('POST /deserialization', function () {
    [$status, $headers, $body] = Contract::handle('deserialize', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = Flight::response();
    $response->status($status);
    foreach ($headers as $key => $value) $response->header($key, $value);
    $response->write($body);
});
Flight::route('POST /upload', function () {
    [$status, $headers, $body] = Contract::handle('upload', null, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
        fn () => file_get_contents('php://input'), fn () => Contract::uploaded($_FILES['file'] ?? null));
    $response = Flight::response();
    $response->status($status);
    foreach ($headers as $key => $value) $response->header($key, $value);
    $response->write($body);
});

Flight::start();
