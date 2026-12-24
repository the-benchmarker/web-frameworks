<?php

use Psr\Http\Message\ResponseInterface as Response;
use Psr\Http\Message\ServerRequestInterface as Request;
use Spiral\Goridge\StreamRelay;
use Slim\Factory\AppFactory;
use Slim\Psr7\Factory\ServerRequestFactory;
use Slim\Psr7\Factory\StreamFactory;
use Slim\Psr7\Factory\UploadedFileFactory;
use Spiral\RoadRunner\Http\PSR7Worker;
use Spiral\RoadRunner\Worker;

require __DIR__ . '/../vendor/autoload.php';

$app = AppFactory::create();

require_once __DIR__ . '/../Contract.php';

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

$worker = new PSR7Worker(
    Worker::create(),
    new ServerRequestFactory(),
    new StreamFactory(),
    new UploadedFileFactory()
);

while ($req = $worker->waitRequest()) {
    try {
        $worker->respond($app->handle($req));
    } catch (\Throwable $e) {
        $worker->getWorker()->error((string)$e);
    }
}
