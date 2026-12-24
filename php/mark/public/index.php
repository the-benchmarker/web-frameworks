<?php

use Mark\App;
use Workerman\Protocols\Http\Response;

require __DIR__ . '/../vendor/autoload.php';
require_once __DIR__ . '/../Contract.php';

$api = new App('http://0.0.0.0:3000');
$api->count = max(1, (int) shell_exec('nproc'));
$api->reusePort = true;
$respond = static function ($request, string $route, ?string $id = null): Response {
    [$status, $headers, $body] = \Contract::handle(
        $route, $id, $request->queryString(), $request->header('content-type', ''),
        fn () => $request->rawBody(), fn () => \Contract::uploaded($request->file('file'))
    );
    return new Response($status, $headers, $body);
};

$api->get('/', static fn ($request) => $respond($request, 'empty'));

$api->get('/user/{id}', static fn ($request, $id) => $respond($request, 'user', rawurldecode($id)));

$api->post('/user', static fn ($request) => $respond($request, 'empty'));

$api->get('/serialization', static fn ($request) => $respond($request, 'serialize'));

$api->post('/deserialization', static fn ($request) => $respond($request, 'deserialize'));

$api->post('/upload', static fn ($request) => $respond($request, 'upload'));

$api->start();
