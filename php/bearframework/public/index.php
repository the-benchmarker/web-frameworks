<?php

use BearFramework\App;

require __DIR__ . '/../vendor/autoload.php';
require_once __DIR__ . '/../Contract.php';

$app = new App();
$respond = static function (string $route, ?string $id = null): App\Response {
    [$status, $headers, $body] = \Contract::globals($route, $id);
    $response = new App\Response($body);
    $response->statusCode = $status;
    foreach ($headers as $key => $value) $response->headers->set($key, $value);
    return $response;
};

$app->routes
    ->add('/', static fn (App\Request $request) => $respond('empty'))
    ->add('/user/?', static fn (App\Request $request) => $respond('user', $request->path->getSegment(1)))
    ->add('POST /user', static fn (App\Request $request) => $respond('empty'))
    ->add('/serialization', static fn (App\Request $request) => $respond('serialize'))
    ->add('POST /deserialization', static fn (App\Request $request) => $respond('deserialize'))
    ->add('POST /upload', static fn (App\Request $request) => $respond('upload'))
;

$app->run();
