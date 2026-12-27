<?php

declare(strict_types=1);

namespace App;

use Chubbyphp\Framework\Application;
use Chubbyphp\Framework\Middleware\ExceptionMiddleware;
use Chubbyphp\Framework\Middleware\RouteMatcherMiddleware;
use Chubbyphp\Framework\Router\FastRoute\RouteMatcher;
use Chubbyphp\Framework\Router\Route;
use Chubbyphp\Framework\Router\RoutesByName;
use Chubbyphp\SwooleRequestHandler\OnRequest;
use Chubbyphp\SwooleRequestHandler\PsrRequestFactory;
use Chubbyphp\SwooleRequestHandler\SwooleResponseEmitter;
use Psr\Http\Message\ResponseFactoryInterface;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Message\UploadedFileInterface;
use Psr\Http\Server\RequestHandlerInterface;
use Slim\Psr7\Factory\ResponseFactory;
use Slim\Psr7\Factory\ServerRequestFactory;
use Slim\Psr7\Factory\StreamFactory;
use Slim\Psr7\Factory\UploadedFileFactory;
use Swoole\Http\Server;

$loader = require __DIR__ . '/../vendor/autoload.php';

$responseFactory = new ResponseFactory();

$app = new Application([
    new ExceptionMiddleware($responseFactory, true),
    new RouteMatcherMiddleware(new RouteMatcher(new RoutesByName([
        Route::get('/', 'home', new class ($responseFactory) implements RequestHandlerInterface {
            public function __construct(private ResponseFactoryInterface $responseFactory)
            {
            }
            public function handle(ServerRequestInterface $request): ResponseInterface
            {
                return $this->responseFactory->createResponse();
            }
        }),
        Route::get('/user/{id}', 'user_view', new class ($responseFactory) implements RequestHandlerInterface {
            public function __construct(private ResponseFactoryInterface $responseFactory)
            {
            }
            public function handle(ServerRequestInterface $request): ResponseInterface
            {
                $response = $this->responseFactory->createResponse();
                $id = $request->getAttribute('id');
                if (!is_string($id) || !preg_match('/\A[0-9]{8}\z/D', $id)) {
                    return $response->withStatus(400);
                }
                $response->getBody()->write(json_encode(['id' => $id], JSON_THROW_ON_ERROR));

                return $response->withHeader('Content-Type', 'application/json');
            }
        }),
        Route::post('/user', 'user_list', new class ($responseFactory) implements RequestHandlerInterface {
            public function __construct(private ResponseFactoryInterface $responseFactory)
            {
            }
            public function handle(ServerRequestInterface $request): ResponseInterface
            {
                return $this->responseFactory->createResponse();
            }
        }),
        Route::get('/serialization', 'serialization', new class ($responseFactory) implements RequestHandlerInterface {
            public function __construct(private ResponseFactoryInterface $responseFactory)
            {
            }
            public function handle(ServerRequestInterface $request): ResponseInterface
            {
                $response = $this->responseFactory->createResponse();
                $parts = explode('&', $request->getUri()->getQuery());
                if (count($parts) !== 1) {
                    return $response->withStatus(400);
                }
                $pair = explode('=', $parts[0], 2);
                $name = urldecode($pair[0]);
                $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
                if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
                    return $response->withStatus(400);
                }
                $response->getBody()->write(json_encode(array_fill(0, 100, ['seed' => $seed]), JSON_THROW_ON_ERROR));

                return $response->withHeader('Content-Type', 'application/json');
            }
        }),
        Route::post('/deserialization', 'deserialization', new class ($responseFactory) implements RequestHandlerInterface {
            public function __construct(private ResponseFactoryInterface $responseFactory)
            {
            }
            public function handle(ServerRequestInterface $request): ResponseInterface
            {
                $response = $this->responseFactory->createResponse();
                $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
                if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
                    && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
                    return $response->withStatus(415);
                }
                if ($request->getUri()->getQuery() !== '') {
                    return $response->withStatus(400);
                }
                try {
                    $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
                } catch (\JsonException $error) {
                    return $response->withStatus(400);
                }
                if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
                    return $response->withStatus(400);
                }
                $checksum = 0;
                foreach ($data->items as $item) {
                    if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                        || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                        || floor($item->id) !== (float) $item->id) {
                        return $response->withStatus(400);
                    }
                    $checksum += (int) $item->id;
                }
                $response->getBody()->write(json_encode(['count' => count($data->items), 'checksum' => $checksum], JSON_THROW_ON_ERROR));

                return $response->withHeader('Content-Type', 'application/json');
            }
        }),
        Route::post('/upload', 'upload', new class ($responseFactory) implements RequestHandlerInterface {
            public function __construct(private ResponseFactoryInterface $responseFactory)
            {
            }
            public function handle(ServerRequestInterface $request): ResponseInterface
            {
                $response = $this->responseFactory->createResponse();
                $contentType = $request->getHeaderLine('Content-Type');
                $type = strtolower(trim(explode(';', $contentType, 2)[0]));
                if ($type !== 'multipart/form-data') {
                    return $response->withStatus(415);
                }
                $boundary = null;
                if (preg_match('/;\s*boundary\s*=\s*"([^"]*)"/i', $contentType, $matches)) {
                    $boundary = $matches[1];
                } elseif (preg_match('/;\s*boundary\s*=\s*([^;\s]+)/i', $contentType, $matches)) {
                    $boundary = $matches[1];
                }
                if ($boundary === null || $boundary === '') {
                    return $response->withStatus(400);
                }
                if ($request->getUri()->getQuery() !== '') {
                    return $response->withStatus(400);
                }
                $file = $request->getUploadedFiles()['file'] ?? null;
                $parsedBody = $request->getParsedBody();
                if (!$file instanceof UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
                    || $file->getClientFilename() === '' || (is_array($parsedBody) && array_key_exists('file', $parsedBody))) {
                    return $response->withStatus(400);
                }
                $stream = $file->getStream();
                $hash = hash_init('sha256');
                $first = null;
                $last = null;
                while (!$stream->eof()) {
                    $chunk = $stream->read(65536);
                    if ($chunk !== '') {
                        $first ??= ord($chunk[0]);
                        $last = ord($chunk[strlen($chunk) - 1]);
                        hash_update($hash, $chunk);
                    }
                }
                $response->getBody()->write(json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)], JSON_THROW_ON_ERROR));

                return $response->withHeader('Content-Type', 'application/json');
            }
        }),
    ]), sys_get_temp_dir() . '/chubbyphp-swoole.php')),
]);

$server = new Server('0.0.0.0', 3000);

$server->set([
    'worker_num' => swoole_cpu_num() * 2,
    'enable_coroutine' => false,
    'log_file' => '/dev/null',
    'log_level' => SWOOLE_LOG_ERROR,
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
