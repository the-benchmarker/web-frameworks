<?php

// Ice normalizes some path characters before routing. Validate the raw path
// first so dotted, whitespace, and encoded IDs cannot be rewritten into valid ones.
$path = parse_url($_SERVER['REQUEST_URI'] ?? '', PHP_URL_PATH);
if (is_string($path) && str_starts_with($path, '/user/')) {
    $id = rawurldecode(substr($path, strlen('/user/')));
    if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
        http_response_code(400);
        exit;
    }
}

$di = new \Ice\Di();

$di->loader
    ->addNamespace('App', __DIR__ . '/../App')
    ->register();

$di->dispatcher
    ->setNamespace('App');

$di->router
   ->setRoutes([
    ['*', '[/{action}[/{id}]]', ['action' => '\w+']],
    ['GET', '/']
   ]);

$app = new \Ice\Mvc\App($di);

echo $app->handle();
