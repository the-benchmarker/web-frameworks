<?php

require_once __DIR__ . '/vendor/autoload.php';
require_once __DIR__ . '/ChunkedHttp.php';

\Workerman\Protocols\Http::enableCache(false);

! defined('WORKERS_COUNT') && define('WORKERS_COUNT', shell_exec('nproc'));

use Comet\Comet;

Workerman\Worker::$logFile = '/dev/null';

$app = new Comet([
    'port'    => 3000,
    'workers' => intval(WORKERS_COUNT),
]);

// Validate the raw query string: exactly one parameter named seed with 8 lowercase letters
$seedFromQuery = static function (string $query): ?string {
    $parts = explode('&', $query);
    if (count($parts) !== 1) {
        return null;
    }
    $pair = explode('=', $parts[0], 2);
    $name = urldecode($pair[0]);
    $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
    return 'seed' === $name && preg_match('/\A[a-z]{8}\z/D', $seed) ? $seed : null;
};

// Check the JSON media type of the request, parameters like charset are allowed
$isJsonType = static function (string $contentType): bool {
    $type = strtolower(trim(explode(';', $contentType, 2)[0]));
    return in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
        || preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type);
};

// RFC 2046 boundary: 1-70 bchars without a trailing space, null when missing or invalid
$boundaryFromType = static function (string $contentType): ?string {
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
        return null;
    }

    return $boundary;
};

// The only selected file part of the "file" field, null for a malformed body,
// a text "file" field, or anything but exactly one selected file.
$singleFilePart = static function (string $body, string $boundary): ?array {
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
};

$app->get('/', function ($request, $response) {
    return $response;
});

$app->post('/user', function ($request, $response) {
    return $response;
});

$app->get('/user/{id}', function ($request, $response, $args) {
    $id = $args['id']; // Slim decodes the path before matching the route
    if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
        return $response->withStatus(400);
    }

    return $response->with(['id' => $id]);
});

$app->get('/serialization', function ($request, $response) use ($seedFromQuery) {
    $seed = $seedFromQuery($request->getUri()->getQuery());
    if (null === $seed) {
        return $response->withStatus(400);
    }

    return $response->with(array_fill(0, 100, ['seed' => $seed]));
});

$app->post('/deserialization', function ($request, $response) use ($isJsonType) {
    if (! $isJsonType($request->getHeaderLine('Content-Type'))) {
        return $response->withStatus(415);
    }
    if ('' !== $request->getUri()->getQuery()) {
        return $response->withStatus(400);
    }
    try {
        $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
    } catch (JsonException $error) {
        return $response->withStatus(400);
    }
    if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
        return $response->withStatus(400);
    }
    $checksum = 0;
    foreach ($data->items as $item) {
        if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
            || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
            || floor($item->id) !== (float) $item->id) {
            return $response->withStatus(400);
        }
        $checksum += (int) $item->id;
    }

    return $response->with(['count' => count($data->items), 'checksum' => $checksum]);
});

$app->post('/upload', function ($request, $response) use ($boundaryFromType, $singleFilePart) {
    $contentType = $request->getHeaderLine('Content-Type');
    if ('multipart/form-data' !== strtolower(trim(explode(';', $contentType, 2)[0]))) {
        return $response->withStatus(415);
    }
    $boundary = $boundaryFromType($contentType);
    if (null === $boundary) {
        return $response->withStatus(400);
    }
    // A query parameter named "file" cannot supply the file; unrelated parameters are allowed.
    $query = $request->getUri()->getQuery();
    if ('' !== $query) {
        foreach (explode('&', $query) as $param) {
            $pair = explode('=', $param, 2);
            if (urldecode($pair[0]) === 'file') {
                return $response->withStatus(400);
            }
        }
    }
    // The framework file API keeps only the last part of a repeated name and drops
    // unselected parts, so the raw body is validated here instead
    $file = $singleFilePart((string) $request->getBody(), $boundary);
    if (null === $file) {
        return $response->withStatus(400);
    }
    $contents = $file['contents'];
    $size = strlen($contents);

    return $response->with([
        'first_byte' => 0 === $size ? null : ord($contents[0]),
        'last_byte'  => 0 === $size ? null : ord($contents[$size - 1]),
        'checksum'   => hash('sha256', $contents),
    ]);
});

$app->add(function ($request, $handler) {
    $response = $handler->handle($request);

    return $response->withHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
});

$app->run();
