<?php

require_once __DIR__ . '/vendor/autoload.php';

require_once __DIR__ . '/Contract.php';

use Amp\Cluster\Cluster;
use Amp\Http\Server\DefaultErrorHandler;
use Amp\Http\Server\Driver\SocketClientFactory;
use Amp\Http\Server\Request;
use Amp\Http\Server\RequestHandler;
use Amp\Http\Server\Response;
use Amp\Http\Server\Router;
use Amp\Http\Server\SocketHttpServer;
use Amp\Socket\BindContext;
use Psr\Log\NullLogger;

$logger = new NullLogger();

$server = new SocketHttpServer(
    $logger,
    Cluster::getServerSocketFactory(),
    new SocketClientFactory($logger),
);

$server->expose('0.0.0.0:3000', (new BindContext)->withTcpNoDelay());

$errorHandler = new DefaultErrorHandler();

$router = new Router($server, $logger, $errorHandler);

$dispatch = static function (Request $request, string $route): Response {
    $id = $request->getAttribute(Router::class)['id'] ?? null;
    [$status, $headers, $body] = \Contract::handle(
        $route, $id, $request->getUri()->getQuery(), $request->getHeader('content-type') ?? '',
        fn () => $request->getBody()->buffer(),
        function () use ($request) {
            $form = \Amp\Http\Server\FormParser\Form::fromRequest($request);
            $files = array_values(array_filter($form->getFileArray('file'), fn ($f) => $f->getName() !== ''));
            if ($form->getValueArray('file') || count($files) !== 1) return null;
            return \Contract::bytes($files[0]->getContents());
        }
    );
    return new Response($status, $headers, $body);
};
$router->addRoute('GET', '/', new \Amp\Http\Server\RequestHandler\ClosureRequestHandler(fn (Request $request) => $dispatch($request, 'empty')));
$router->addRoute('GET', '/user/{id}', new \Amp\Http\Server\RequestHandler\ClosureRequestHandler(fn (Request $request) => $dispatch($request, 'user')));
$router->addRoute('POST', '/user', new \Amp\Http\Server\RequestHandler\ClosureRequestHandler(fn (Request $request) => $dispatch($request, 'empty')));
$router->addRoute('GET', '/serialization', new \Amp\Http\Server\RequestHandler\ClosureRequestHandler(fn (Request $request) => $dispatch($request, 'serialize')));
$router->addRoute('POST', '/deserialization', new \Amp\Http\Server\RequestHandler\ClosureRequestHandler(fn (Request $request) => $dispatch($request, 'deserialize')));
$router->addRoute('POST', '/upload', new \Amp\Http\Server\RequestHandler\ClosureRequestHandler(fn (Request $request) => $dispatch($request, 'upload')));

$server->start($router, $errorHandler);

Cluster::awaitTermination();

$server->stop();
