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

$responseFactory = new ResponseFactory();

function queryString(ServerRequestInterface $request): string
{
    $query = $request->getServerParams()['QUERY_STRING'] ?? '';
    return $query !== '' ? $query : $request->getUri()->getQuery();
}

$app = new Application([
    new ExceptionMiddleware($responseFactory, false),
    new class implements \Psr\Http\Server\MiddlewareInterface {
        public function process(ServerRequestInterface $request, RequestHandlerInterface $handler): ResponseInterface
        {
            return $handler->handle($request)->withHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        }
    },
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
                $parts = explode('&', queryString($request));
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
                if (queryString($request) !== '') {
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
                foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
                    $pair = explode('=', $parameter, 2);
                    if (count($pair) === 2 && strtolower(trim($pair[0])) === 'boundary') {
                        $boundary = trim($pair[1]);
                        if (strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"')) {
                            $boundary = substr($boundary, 1, -1);
                        }
                        break;
                    }
                }
                // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space. bcharsnospace includes '='.
                if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
                    return $response->withStatus(400);
                }
                // A query parameter named "file" cannot supply the file; unrelated parameters are allowed.
                $query = queryString($request);
                if ($query !== '') {
                    foreach (explode('&', $query) as $param) {
                        $pair = explode('=', $param, 2);
                        if (urldecode($pair[0]) === 'file') {
                            return $response->withStatus(400);
                        }
                    }
                }
                // PHP's multipart parser keeps only the last part of a repeated name and
                // drops unselected parts, so the raw body is validated here instead.
                $file = self::singleFilePart((string) $request->getBody(), $boundary);
                if ($file === null) {
                    return $response->withStatus(400);
                }
                $contents = $file['contents'];
                $size = strlen($contents);
                $response->getBody()->write(json_encode([
                    'first_byte' => $size === 0 ? null : ord($contents[0]),
                    'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
                    'checksum' => hash('sha256', $contents),
                ], JSON_THROW_ON_ERROR));

                return $response->withHeader('Content-Type', 'application/json');
            }
            // The only selected file part of the "file" field, null for a malformed body,
            // a text "file" field, or anything but exactly one selected file.
            private static function singleFilePart(string $body, string $boundary): ?array
            {
                $delimiter = "\r\n--".$boundary;
                $position = str_starts_with($body, '--'.$boundary) ? -2 : strpos($body, $delimiter);
                $file = null;

                while ($position !== false) {
                    $position += strlen($delimiter);
                    if (substr($body, $position, 2) === '--') {
                        // Closing delimiter: only optional CRLF may follow, no trailing garbage.
                        $rest = substr($body, $position + 2);
                        if ($rest !== '' && $rest !== "\r\n") {
                            return null;
                        }
                        return $file;
                    }
                    if (substr($body, $position, 2) !== "\r\n") {
                        return null;
                    }
                    $headersEnd = strpos($body, "\r\n\r\n", $position);
                    if ($headersEnd === false) {
                        return null;
                    }
                    // Find the next real delimiter, skipping delimiter-like bytes in content.
                    $next = false;
                    $searchPos = $position;
                    while (($p = strpos($body, $delimiter, $searchPos)) !== false) {
                        if ($p < $headersEnd) {
                            return null;
                        }
                        $after = substr($body, $p + strlen($delimiter), 2);
                        if ($after === "\r\n" || $after === '--') {
                            $next = $p;
                            break;
                        }
                        $searchPos = $p + 1;
                    }
                    if ($next === false) {
                        return null;
                    }
                    $headers = substr($body, $position + 2, $headersEnd - $position - 2);
                    if (!preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                        return null;
                    }
                    // Other form fields are irrelevant, only parts named "file" are examined.
                    if (preg_match('/\bname="file"/i', $headers)) {
                        if (!preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
                            return null; // a text field cannot supply the file
                        }
                        if ($match[1] !== '') {
                            if ($file !== null) {
                                return null; // a repeated selected file part
                            }
                            $file = [
                                'filename' => $match[1],
                                'contents' => substr($body, $headersEnd + 4, $next - $headersEnd - 4),
                            ];
                        }
                    }
                    $position = $next;
                }

                return null; // missing or malformed closing delimiter
            }
        }),
    ]), sys_get_temp_dir() . '/chubbyphp-workerman.php')),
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
