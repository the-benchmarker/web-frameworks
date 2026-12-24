<?php

declare(strict_types=1);

namespace App;

use Chubbyphp\Framework\Application;
use Chubbyphp\Framework\Middleware\ExceptionMiddleware;
use Chubbyphp\Framework\Middleware\RouteMatcherMiddleware;
use Chubbyphp\Framework\Router\FastRoute\RouteMatcher;
use Chubbyphp\Framework\Router\Route;
use Chubbyphp\Framework\Router\RoutesByName;
use Chubbyphp\WorkermanRequestHandler\OnMessage;
use Chubbyphp\WorkermanRequestHandler\PsrRequestFactory;
use Chubbyphp\WorkermanRequestHandler\WorkermanResponseEmitter;
use Psr\Http\Message\ResponseFactoryInterface;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Server\RequestHandlerInterface;
use Slim\Psr7\Factory\ResponseFactory;
use Slim\Psr7\Factory\ServerRequestFactory;
use Slim\Psr7\Factory\StreamFactory;
use Slim\Psr7\Factory\UploadedFileFactory;
use Workerman\Worker;

$loader = require __DIR__ . '/../vendor/autoload.php';

require_once __DIR__ . '/../Contract.php';

final class Endpoint implements RequestHandlerInterface
{
    public function __construct(private ResponseFactoryInterface $factory, private string $route) {}

    public function handle(ServerRequestInterface $request): ResponseInterface
    {
        $id = $this->route === 'user' ? $request->getAttribute('id') : null;
        return \Contract::psr($request, $this->factory->createResponse(), $this->route, $id);
    }
}

$responseFactory = new ResponseFactory();
$app = new Application([
    new ExceptionMiddleware($responseFactory, false),
    new RouteMatcherMiddleware(new RouteMatcher(new RoutesByName([
        Route::get('/', 'route_0', new Endpoint($responseFactory, 'empty')),
        Route::get('/user/{id}', 'route_1', new Endpoint($responseFactory, 'user')),
        Route::post('/user', 'route_2', new Endpoint($responseFactory, 'empty')),
        Route::get('/serialization', 'route_3', new Endpoint($responseFactory, 'serialize')),
        Route::post('/deserialization', 'route_4', new Endpoint($responseFactory, 'deserialize')),
        Route::post('/upload', 'route_5', new Endpoint($responseFactory, 'upload')),
    ]), sys_get_temp_dir() . '/chubbyphp-v2.php')),
]);

$server = new Worker('http://0.0.0.0:3000');

$server->count = shell_exec('nproc') ? intval(shell_exec('nproc')) : 32;

$server->onMessage = new OnMessage(
    new PsrRequestFactory(
        new ServerRequestFactory(),
        new StreamFactory(),
        new UploadedFileFactory()
    ),
    new WorkermanResponseEmitter(),
    $app
);

Worker::$logFile = '/dev/null';
Worker::runAll();
