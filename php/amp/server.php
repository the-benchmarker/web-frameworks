<?php

require_once __DIR__ . '/vendor/autoload.php';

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

$json = static function (array $data, int $status = 200): Response {
    return new Response(
        status: $status,
        headers: ['content-type' => 'application/json'],
        body: json_encode($data),
    );
};

$readBody = static function (Request $request): string {
    $body = '';
    $stream = $request->getBody();
    while (null !== $chunk = $stream->read()) {
        $body .= $chunk;
    }
    return $body;
};

$router->addRoute('GET', '/', new class implements RequestHandler {
    public function handleRequest(Request $request): Response
    {
        return new Response();
    }
});

$router->addRoute('GET', '/user/{id}', new class($json) implements RequestHandler {
    public function __construct(private $json) {}

    public function handleRequest(Request $request): Response
    {
        $id = $request->getAttribute(Router::class)['id'];
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return new Response(status: 400);
        }
        return ($this->json)(['id' => $id]);
    }
});

$router->addRoute('POST', '/user', new class implements RequestHandler {
    public function handleRequest(Request $request): Response
    {
        return new Response();
    }
});

$router->addRoute('GET', '/serialization', new class($json) implements RequestHandler {
    public function __construct(private $json) {}

    public function handleRequest(Request $request): Response
    {
        $query = $request->getUri()->getQuery();
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return new Response(status: 400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return new Response(status: 400);
        }
        return ($this->json)(array_fill(0, 100, ['seed' => $seed]));
    }
});

$router->addRoute('POST', '/deserialization', new class($json, $readBody) implements RequestHandler {
    public function __construct(private $json, private $readBody) {}

    public function handleRequest(Request $request): Response
    {
        $type = strtolower(trim(explode(';', $request->getHeader('content-type') ?? '', 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return new Response(status: 415);
        }
        if ($request->getUri()->getQuery() !== '') {
            return new Response(status: 400);
        }
        $body = ($this->readBody)($request);
        try {
            $data = json_decode($body, false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $error) {
            return new Response(status: 400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return new Response(status: 400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return new Response(status: 400);
            }
            $checksum += (int) $item->id;
        }
        return ($this->json)(['count' => count($data->items), 'checksum' => $checksum]);
    }
});

$router->addRoute('POST', '/upload', new class($json, $readBody) implements RequestHandler {
    public function __construct(private $json, private $readBody) {}

    public function handleRequest(Request $request): Response
    {
        $contentType = $request->getHeader('content-type') ?? '';
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            return new Response(status: 415);
        }
        if ($request->getUri()->getQuery() !== '') {
            return new Response(status: 400);
        }
        if (!preg_match('/boundary=([^;]+)/i', $contentType, $matches)) {
            return new Response(status: 400);
        }
        $boundary = trim($matches[1], '"');
        $body = ($this->readBody)($request);
        $delimiter = '--' . $boundary;
        $parts = explode($delimiter, $body);
        $fileContent = null;
        $fileCount = 0;
        foreach ($parts as $part) {
            $part = trim($part, "\r\n");
            if ($part === '' || $part === '--') {
                continue;
            }
            $headerEnd = strpos($part, "\r\n\r\n");
            $separatorLength = 4;
            if ($headerEnd === false) {
                $headerEnd = strpos($part, "\n\n");
                $separatorLength = 2;
            }
            if ($headerEnd === false) {
                continue;
            }
            $headers = substr($part, 0, $headerEnd);
            $content = substr($part, $headerEnd + $separatorLength);
            if (preg_match('/Content-Disposition:.*name="file".*filename="([^"]*)"/i', $headers, $fm)) {
                if ($fm[1] === '') {
                    continue; // unselected file input
                }
                $fileCount++;
                $fileContent = preg_replace('/\r\n$/', '', $content);
            }
        }
        if ($fileCount !== 1 || $fileContent === null) {
            return new Response(status: 400);
        }
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        $length = strlen($fileContent);
        if ($length > 0) {
            $first = ord($fileContent[0]);
            $last = ord($fileContent[$length - 1]);
        }
        hash_update($hash, $fileContent);
        return ($this->json)([
            'first_byte' => $first,
            'last_byte' => $last,
            'checksum' => hash_final($hash),
        ]);
    }
});

$server->start($router, $errorHandler);

Cluster::awaitTermination();

$server->stop();
