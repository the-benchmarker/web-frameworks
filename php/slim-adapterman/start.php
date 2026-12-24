<?php

use Psr\Http\Message\ResponseInterface as Response;
use Psr\Http\Message\ServerRequestInterface as Request;
use Slim\Factory\AppFactory;

require __DIR__ . '/vendor/autoload.php';

global $app;

$app = AppFactory::create();

require_once __DIR__ . '/Contract.php';

$app->get('/', function (Request $request, Response $response, array $args = []): Response {
    return Contract::psr($request, $response, 'empty');
});

$app->get('/user/{id}', function (Request $request, Response $response, array $args = []): Response {
    return Contract::psr($request, $response, 'user', $args['id']);
});

$app->post('/user', function (Request $request, Response $response, array $args = []): Response {
    return Contract::psr($request, $response, 'empty');
});

$app->get('/serialization', function (Request $request, Response $response, array $args = []): Response {
    return Contract::psr($request, $response, 'serialize');
});

$app->post('/deserialization', function (Request $request, Response $response, array $args = []): Response {
    return Contract::psr($request, $response, 'deserialize');
});

$app->post('/upload', function (Request $request, Response $response, array $args = []): Response {
    return Contract::psr($request, $response, 'upload');
});

//$app->run();
function run(): string
{
    global $app;
    ob_start();

    $app->run();

    return ob_get_clean();
}
