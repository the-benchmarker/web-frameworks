<?php

use Chubbyphp\SwooleRequestHandler\OnRequest;
use Chubbyphp\SwooleRequestHandler\PsrRequestFactory;
use Chubbyphp\SwooleRequestHandler\SwooleResponseEmitter;
use Psr\Http\Message\ResponseInterface as Response;
use Psr\Http\Message\ServerRequestInterface as Request;
use Slim\Factory\AppFactory;
use Slim\Psr7\Factory\ServerRequestFactory;
use Slim\Psr7\Factory\StreamFactory;
use Slim\Psr7\Factory\UploadedFileFactory;
use Swoole\Http\Server;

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

$server = new Server('0.0.0.0', 3000);

$server->set([
    'log_file' => '/dev/null',
    'log_level' => SWOOLE_LOG_ERROR,
    'worker_num' => swoole_cpu_num(),
    'enable_coroutine' => false,
    'enable_reuse_port' => true,
    'http_compression'  => false,
]);

$server->on('request', new OnRequest(
    new PsrRequestFactory(
        new ServerRequestFactory(),
        new StreamFactory(),
        new UploadedFileFactory()
    ),
    new SwooleResponseEmitter(),
    $app
));

$server->start();
