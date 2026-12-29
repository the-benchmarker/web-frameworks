<?php

require_once __DIR__ . '/vendor/autoload.php';

use Amp\Cluster\Cluster;
use Amp\Http\Server\DefaultErrorHandler;
use Amp\Http\Server\Driver\DefaultHttpDriverFactory;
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
    httpDriverFactory: new DefaultHttpDriverFactory($logger, bodySizeLimit: 1024 * 1024),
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
        if (strtolower(trim(explode(';', $contentType, 2)[0])) !== 'multipart/form-data') {
            return new Response(status: 415);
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
            return new Response(status: 400);
        }
        // A query parameter named "file" cannot supply the file; unrelated parameters are allowed.
        $query = $request->getUri()->getQuery();
        if ($query !== '') {
            foreach (explode('&', $query) as $param) {
                $pair = explode('=', $param, 2);
                if (urldecode($pair[0]) === 'file') {
                    return new Response(status: 400);
                }
            }
        }
        // PHP's own multipart parser keeps only the last part of a repeated name
        // and accepts truncated bodies, so the raw body is checked here instead.
        $file = $this->singleFilePart(($this->readBody)($request), $boundary);
        if ($file === null) {
            return new Response(status: 400);
        }
        $contents = $file['contents'];
        $size = strlen($contents);
        return ($this->json)([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }

    // The only selected file part of the "file" field, null for a malformed body,
    // a text "file" field, or anything but exactly one selected file.
    private function singleFilePart(string $body, string $boundary): ?array
    {
        $delimiter = "\r\n--" . $boundary;
        // The first delimiter opens the body, so it has no leading CRLF.
        $position = str_starts_with($body, '--' . $boundary) ? -2 : strpos($body, $delimiter);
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
});

$server->start($router, $errorHandler);

Cluster::awaitTermination();

$server->stop();
