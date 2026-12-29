<?php

use Mark\App;
use Workerman\Protocols\Http\Response;

require __DIR__.'/../vendor/autoload.php';

$api = new App('http://0.0.0.0:3000');

$api->count = shell_exec('nproc') ?: 8;
$api->reusePort = true;

// Validate the raw query string: exactly one parameter named seed with 8 lowercase letters
$seedFromQuery = function (string $query): ?string {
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
$isJsonType = function (string $contentType): bool {
    $type = strtolower(trim(explode(';', $contentType, 2)[0]));

    return in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
        || preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type);
};

// RFC 2046 boundary: 1-70 bchars without a trailing space, null when missing or invalid
$boundaryFromType = function (string $contentType): ?string {
    foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
        $pair = explode('=', $parameter, 2);
        if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
            $boundary = trim($pair[1]);
            if (str_starts_with($boundary, '"')) {
                $boundary = substr($boundary, 1, -1);
            }

            // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space.
            return preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary) ? $boundary : null;
        }
    }

    return null;
};

// The single selected file part named "file" of a multipart body, null when invalid.
// Parts with filename="" are unselected inputs and are ignored, a text field named
// "file" or a repeated selected file part make the body invalid.
$singleFilePart = function (string $body, string $boundary): ?array {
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

$dateHeaders = static fn(): array => ['Date' => gmdate('D, d M Y H:i:s') . ' GMT'];

$jsonResponse = function (array $data) use ($dateHeaders): Response {
    return new Response(200, ['Content-Type' => 'application/json'] + $dateHeaders(), json_encode($data));
};

$errorResponse = function (int $status) use ($dateHeaders): Response {
    return new Response($status, $dateHeaders(), '');
};

$api->get('/', fn() => new Response(200, $dateHeaders(), ''));

$api->post('/user', fn() => new Response(200, $dateHeaders(), ''));

$api->get('/user/{id}', function ($request, $id) use ($jsonResponse, $errorResponse) {
    $id = urldecode($id); // FastRoute matches the raw (encoded) path
    if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
        return $errorResponse(400);
    }

    return $jsonResponse(['id' => $id]);
});

$api->get('/serialization', function ($request) use ($seedFromQuery, $jsonResponse, $errorResponse) {
    $seed = $seedFromQuery($request->queryString());
    if (null === $seed) {
        return $errorResponse(400);
    }

    return $jsonResponse(array_fill(0, 100, ['seed' => $seed]));
});

$api->post('/deserialization', function ($request) use ($isJsonType, $jsonResponse, $errorResponse) {
    if (! $isJsonType((string) $request->header('content-type'))) {
        return $errorResponse(415);
    }
    if ('' !== $request->queryString()) {
        return $errorResponse(400);
    }
    try {
        $data = json_decode($request->rawBody(), false, 512, JSON_THROW_ON_ERROR);
    } catch (JsonException $e) {
        return $errorResponse(400);
    }
    if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
        return $errorResponse(400);
    }
    $checksum = 0;
    foreach ($data->items as $item) {
        if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
            || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
            || floor($item->id) !== (float) $item->id) {
            return $errorResponse(400);
        }
        $checksum += (int) $item->id;
    }

    return $jsonResponse(['count' => count($data->items), 'checksum' => $checksum]);
});

$api->post('/upload', function ($request) use ($boundaryFromType, $singleFilePart, $jsonResponse, $errorResponse) {
    $contentType = (string) $request->header('content-type');
    if ('multipart/form-data' !== strtolower(trim(explode(';', $contentType, 2)[0]))) {
        return $errorResponse(415);
    }
    $boundary = $boundaryFromType($contentType);
    if (null === $boundary) {
        return $errorResponse(400);
    }
    // The framework file API keeps only the last part of a repeated name, so the
    // raw body is checked to enforce exactly one selected file part
    $file = $singleFilePart($request->rawBody(), $boundary);
    if (null === $file) {
        return $errorResponse(400);
    }
    $uploaded = $request->file('file');
    if (is_array($uploaded) && UPLOAD_ERR_OK === ($uploaded['error'] ?? UPLOAD_ERR_NO_FILE)
        && '' !== ($uploaded['name'] ?? '') && is_file($uploaded['tmp_name'] ?? '')) {
        $contents = file_get_contents($uploaded['tmp_name']);
    } else {
        $contents = $file['contents'];
    }
    $size = strlen($contents);

    return $jsonResponse([
        'first_byte' => 0 === $size ? null : ord($contents[0]),
        'last_byte'  => 0 === $size ? null : ord($contents[$size - 1]),
        'checksum'   => hash('sha256', $contents),
    ]);
});

\Workerman\Worker::$logFile = '/dev/null';
$api->start();
