<?php

use laylatichy\nano\core\request\Request;
use laylatichy\nano\core\response\Response;

require_once __DIR__ . '/../vendor/autoload.php';
require_once __DIR__ . '/../Contract.php';
useNano();

$respond = static function (Request $request, string $route, ?string $id = null): Response {
    [$status, $headers, $body] = \Contract::globals($route, $id);
    $response = useResponse()->withText($body)->withStatus($status);
    foreach ($headers as $key => $value) $response = $response->withHeader($key, $value);
    return $response;
};

useRouter()->get('/', static fn (Request $request) => $respond($request, 'empty'));

useRouter()->get('/user/{id}', static fn (Request $request, string $id) => $respond($request, 'user', rawurldecode($id)));

useRouter()->post('/user', static fn (Request $request) => $respond($request, 'empty'));

useRouter()->get('/serialization', static fn (Request $request) => $respond($request, 'serialize'));

useRouter()->post('/deserialization', static fn (Request $request) => $respond($request, 'deserialize'));

useRouter()->post('/upload', static fn (Request $request) => $respond($request, 'upload'));

useNano()->start();
