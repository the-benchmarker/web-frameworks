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

$json = static function (Response $response, mixed $value): Response {
    $response->getBody()->write(json_encode($value, JSON_THROW_ON_ERROR));
    return $response->withHeader('Content-Type', 'application/json');
};

// The single selected file part named "file" of a multipart body, null when the
// body is malformed, a text field supplies "file", or more than one file part is
// selected. Parts with filename="" are unselected inputs and are ignored.
$singleFilePart = static function (string $body, string $boundary): ?array {
    $delimiter = "\r\n--" . $boundary;
    // The first delimiter opens the body, so it has no leading CRLF.
    $position = str_starts_with($body, '--' . $boundary) ? -2 : strpos($body, $delimiter);
    if ($position === false) {
        return null;
    }
    $file = null;

    while (true) {
        $position += strlen($delimiter);
        if (substr($body, $position, 2) === '--') {
            // Closing delimiter: only optional CRLF and epilogue may follow.
            $rest = substr($body, $position + 2);
            if ($rest !== '' && !str_starts_with($rest, "\r\n")) {
                return null; // trailing garbage after closing delimiter
            }
            return $file;
        }
        if (substr($body, $position, 2) !== "\r\n") {
            return null;
        }
        $position += 2;
        $headersEnd = strpos($body, "\r\n\r\n", $position);
        if ($headersEnd === false) {
            return null;
        }
        $headers = substr($body, $position, $headersEnd - $position);
        if (!preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
            return null;
        }
        $contentStart = $headersEnd + 4;
        // Find the next real delimiter: \r\n--boundary followed by CRLF or --.
        $next = false;
        $searchFrom = $contentStart;
        while (($candidate = strpos($body, $delimiter, $searchFrom)) !== false) {
            $after = $candidate + strlen($delimiter);
            $tag = substr($body, $after, 2);
            if ($tag === "\r\n" || $tag === '--') {
                $next = $candidate;
                break;
            }
            $searchFrom = $candidate + 1;
        }
        if ($next === false) {
            return null; // missing closing delimiter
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
                    'contents' => substr($body, $contentStart, $next - $contentStart),
                ];
            }
        }
        $position = $next;
    }
};

$app->get('/', static fn (Request $request, Response $response): Response => $response);
$app->post('/user', static fn (Request $request, Response $response): Response => $response);

$app->get('/user/{id}', static function (Request $request, Response $response, array $args) use ($json): Response {
    $id = urldecode($args['id']); // FastRoute matches the raw (encoded) path
    if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
        return $response->withStatus(400);
    }

    return $json($response, ['id' => $id]);
});

$app->get('/serialization', static function (Request $request, Response $response) use ($json): Response {
    $query = $request->getUri()->getQuery();
    $parts = explode('&', $query);
    if (count($parts) !== 1) {
        return $response->withStatus(400);
    }
    $pair = explode('=', $parts[0], 2);
    $name = urldecode($pair[0]);
    $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
    if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
        return $response->withStatus(400);
    }

    return $json($response, array_fill(0, 100, ['seed' => $seed]));
});

$app->post('/deserialization', static function (Request $request, Response $response) use ($json): Response {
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
    } catch (JsonException $error) {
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

    return $json($response, ['count' => count($data->items), 'checksum' => $checksum]);
});

$app->post('/upload', static function (Request $request, Response $response) use ($json, $singleFilePart): Response {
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
    // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space.
    if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
        return $response->withStatus(400);
    }
    // Swoole parses multipart bodies into post and files maps that keep only the
    // last part of a repeated name, so the raw body is checked here.
    $file = $singleFilePart((string) $request->getBody(), $boundary);
    if ($file === null) {
        return $response->withStatus(400);
    }
    $contents = $file['contents'];
    $size = strlen($contents);

    return $json($response, [
        'first_byte' => $size === 0 ? null : ord($contents[0]),
        'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
        'checksum' => hash('sha256', $contents),
    ]);
});

$server = new Server('0.0.0.0', 3000);

$server->set([
    'log_file' => '/dev/null',
    'log_level' => SWOOLE_LOG_ERROR,
    'worker_num' => swoole_cpu_num(),
    'enable_coroutine' => false,
    // Swoole consumes a multipart body while parsing it into post/files,
    // which leaves the PSR-7 body empty; /upload reads the raw body.
    'http_parse_post' => false,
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
