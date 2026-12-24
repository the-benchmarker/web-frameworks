<?php

require_once __DIR__ . '/vendor/autoload.php';
require_once __DIR__ . '/Contract.php';

use FrameworkX\App;
use FrameworkX\Container;
use FrameworkX\Io\LogStreamHandler;
use FrameworkX\Runner\HttpServerRunner;
use React\Http\Middleware\StreamingRequestMiddleware;
use React\Http\Middleware\LimitConcurrentRequestsMiddleware;
use React\Http\Middleware\RequestBodyBufferMiddleware;
use React\Http\Middleware\RequestBodyParserMiddleware;
use Psr\Http\Message\ServerRequestInterface;
use React\Http\Message\Response;

$container = new Container([
    HttpServerRunner::class => static function (?string $listen = null) {
        return new HttpServerRunner(new LogStreamHandler('/dev/null'), $listen, [
            new StreamingRequestMiddleware(),
            new LimitConcurrentRequestsMiddleware(10),
            new RequestBodyBufferMiddleware('16M'),
            new RequestBodyParserMiddleware('8M'),
        ]);
    },
]);
$app = new App($container);

$app->get('/', function (ServerRequestInterface $request) {
    [$status, $headers, $body] = Contract::handle('empty', null, $request->getUri()->getQuery(), $request->getHeaderLine('Content-Type'),
        fn () => (string) $request->getBody(), function () use ($request) {
            $file = $request->getUploadedFiles()['file'] ?? null;
            return $file instanceof \Psr\Http\Message\UploadedFileInterface && $file->getError() === UPLOAD_ERR_OK && $file->getClientFilename() !== '' ? $file->getStream() : null;
        });
    return new Response($status, $headers, $body);
});

$app->get('/user/{id}', function (ServerRequestInterface $request) {
    [$status, $headers, $body] = Contract::handle('user', $request->getAttribute('id'), $request->getUri()->getQuery(), $request->getHeaderLine('Content-Type'),
        fn () => (string) $request->getBody(), function () use ($request) {
            $file = $request->getUploadedFiles()['file'] ?? null;
            return $file instanceof \Psr\Http\Message\UploadedFileInterface && $file->getError() === UPLOAD_ERR_OK && $file->getClientFilename() !== '' ? $file->getStream() : null;
        });
    return new Response($status, $headers, $body);
});

$app->post('/user', function (ServerRequestInterface $request) {
    [$status, $headers, $body] = Contract::handle('empty', null, $request->getUri()->getQuery(), $request->getHeaderLine('Content-Type'),
        fn () => (string) $request->getBody(), function () use ($request) {
            $file = $request->getUploadedFiles()['file'] ?? null;
            return $file instanceof \Psr\Http\Message\UploadedFileInterface && $file->getError() === UPLOAD_ERR_OK && $file->getClientFilename() !== '' ? $file->getStream() : null;
        });
    return new Response($status, $headers, $body);
});

$app->get('/serialization', function (ServerRequestInterface $request) {
    [$status, $headers, $body] = Contract::handle('serialize', null, $request->getUri()->getQuery(), $request->getHeaderLine('Content-Type'),
        fn () => (string) $request->getBody(), function () use ($request) {
            $file = $request->getUploadedFiles()['file'] ?? null;
            return $file instanceof \Psr\Http\Message\UploadedFileInterface && $file->getError() === UPLOAD_ERR_OK && $file->getClientFilename() !== '' ? $file->getStream() : null;
        });
    return new Response($status, $headers, $body);
});

$app->post('/deserialization', function (ServerRequestInterface $request) {
    [$status, $headers, $body] = Contract::handle('deserialize', null, $request->getUri()->getQuery(), $request->getHeaderLine('Content-Type'),
        fn () => (string) $request->getBody(), function () use ($request) {
            $file = $request->getUploadedFiles()['file'] ?? null;
            return $file instanceof \Psr\Http\Message\UploadedFileInterface && $file->getError() === UPLOAD_ERR_OK && $file->getClientFilename() !== '' ? $file->getStream() : null;
        });
    return new Response($status, $headers, $body);
});

$app->post('/upload', function (ServerRequestInterface $request) {
    [$status, $headers, $body] = Contract::handle('upload', null, $request->getUri()->getQuery(), $request->getHeaderLine('Content-Type'),
        fn () => (string) $request->getBody(), function () use ($request) {
            $file = $request->getUploadedFiles()['file'] ?? null;
            return $file instanceof \Psr\Http\Message\UploadedFileInterface && $file->getError() === UPLOAD_ERR_OK && $file->getClientFilename() !== '' ? $file->getStream() : null;
        });
    return new Response($status, $headers, $body);
});

$app->run();
