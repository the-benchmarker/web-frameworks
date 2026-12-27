<?php

require_once __DIR__ . '/vendor/autoload.php';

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

// RFC 2046 boundary: 1-70 characters from a restricted set, null when missing or invalid
$boundaryFromType = static function (string $contentType): ?string {
    foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
        $pair = explode('=', $parameter, 2);
        if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
            $boundary = trim($pair[1]);
            if (str_starts_with($boundary, '"')) {
                $boundary = substr($boundary, 1, -1);
            }
            return preg_match('/\A[A-Za-z0-9\'()+_,.\/:=? -]{1,70}\z/D', $boundary) ? $boundary : null;
        }
    }
    return null;
};

// The single selected file part named "file" of a multipart body, null when invalid.
// Parts with filename="" are unselected inputs and are ignored, a text field named
// "file" or a repeated selected file part make the body invalid.
$singleFilePart = static function (string $body, string $boundary): ?array {
    $open = '--' . $boundary;
    if (! str_starts_with($body, $open)) {
        return null;
    }
    $body = substr($body, strlen($open));
    if (str_starts_with($body, "\r\n")) {
        $body = substr($body, 2);
    }
    $parts = explode("\r\n" . $open, $body);
    $closing = array_pop($parts);
    if ("--\r\n" !== $closing && '--' !== $closing) {
        return null; // missing or malformed closing delimiter
    }
    $file = null;
    $count = 0;
    foreach ($parts as $part) {
        if (str_starts_with($part, "\r\n")) {
            $part = substr($part, 2);
        }
        $headerEnd = strpos($part, "\r\n\r\n");
        if (false === $headerEnd) {
            return null;
        }
        $headers = substr($part, 0, $headerEnd);
        $content = substr($part, $headerEnd + 4);
        if (! preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
            return null;
        }
        if (! preg_match('/\bname="file"/i', $headers)) {
            continue; // other form fields are ignored
        }
        if (! preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
            return null; // a text field cannot supply the file
        }
        if ('' === $match[1]) {
            continue; // unselected file input
        }
        $count++;
        $file = ['filename' => $match[1], 'contents' => $content];
    }
    return 1 === $count && null !== $file ? $file : null;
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
    if ('' !== $request->getUri()->getQuery()) {
        return $response->withStatus(400);
    }
    $boundary = $boundaryFromType($contentType);
    if (null === $boundary) {
        return $response->withStatus(400);
    }
    // The framework file API keeps only the last part of a repeated name, so the
    // raw body is checked to enforce exactly one selected file part
    $file = $singleFilePart((string) $request->getBody(), $boundary);
    if (null === $file) {
        return $response->withStatus(400);
    }
    $uploaded = $request->getUploadedFiles()['file'] ?? null;
    if (is_array($uploaded) && UPLOAD_ERR_OK === ($uploaded['error'] ?? UPLOAD_ERR_NO_FILE)
        && '' !== ($uploaded['name'] ?? '') && is_file($uploaded['tmp_name'] ?? '')) {
        $contents = file_get_contents($uploaded['tmp_name']);
    } else {
        $contents = $file['contents'];
    }
    $size = strlen($contents);

    return $response->with([
        'first_byte' => 0 === $size ? null : ord($contents[0]),
        'last_byte'  => 0 === $size ? null : ord($contents[$size - 1]),
        'checksum'   => hash('sha256', $contents),
    ]);
});

$app->run();
