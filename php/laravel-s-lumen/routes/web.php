<?php

require_once __DIR__ . '/../Contract.php';

use Illuminate\Http\Request;

$router->get('/', fn (Request $request) => Contract::foundation($request, 'empty'));
$router->get('/user/{id}', fn (Request $request, string $id) => Contract::foundation($request, 'user', $id));
$router->post('/user', fn (Request $request) => Contract::foundation($request, 'empty'));
$router->get('/serialization', fn (Request $request) => Contract::foundation($request, 'serialize'));
$router->post('/deserialization', fn (Request $request) => Contract::foundation($request, 'deserialize'));
$router->post('/upload', fn (Request $request) => Contract::foundation($request, 'upload'));
