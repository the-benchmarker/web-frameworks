<?php

use Ubiquity\controllers\Router;

/**
 * **************************
 * Ubiquity micro application
 * **************************
 */

Router::get('_default', function () {
    echo '';
});

Router::get('/user/{id}', function ($id) {
    // The path arrives percent-decoded through the nginx rewrite.
    if (!\preg_match('/\A[0-9]{8}\z/D', $id)) {
        \http_response_code(400);
        return;
    }
    \header('Content-Type: application/json');
    echo \json_encode(['id' => $id]);
});

Router::post('/user', function () {
    echo '';
});

Router::get('/serialization', function () {
    // REQUEST_URI keeps the original, unmodified query string.
    $requestUri = $_SERVER['REQUEST_URI'] ?? '';
    $query = ($pos = \strpos($requestUri, '?')) === false ? '' : \substr($requestUri, $pos + 1);
    $parts = \explode('&', $query);
    if (\count($parts) !== 1) {
        \http_response_code(400);
        return;
    }
    $pair = \explode('=', $parts[0], 2);
    $name = \urldecode($pair[0]);
    $seed = isset($pair[1]) ? \urldecode($pair[1]) : '';
    if ($name !== 'seed' || !\preg_match('/\A[a-z]{8}\z/D', $seed)) {
        \http_response_code(400);
        return;
    }
    \header('Content-Type: application/json');
    echo \json_encode(\array_fill(0, 100, ['seed' => $seed]));
});

Router::post('/deserialization', function () {
    $contentType = $_SERVER['CONTENT_TYPE'] ?? '';
    $type = \strtolower(\trim(\explode(';', $contentType, 2)[0]));
    if (!\in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
        && !\preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
        \http_response_code(415);
        return;
    }
    $requestUri = $_SERVER['REQUEST_URI'] ?? '';
    $query = ($pos = \strpos($requestUri, '?')) === false ? '' : \substr($requestUri, $pos + 1);
    if ($query !== '') {
        \http_response_code(400);
        return;
    }
    try {
        $data = \json_decode(\file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
    } catch (\JsonException $error) {
        \http_response_code(400);
        return;
    }
    if (!\is_object($data) || !isset($data->items) || !\is_array($data->items) || \count($data->items) !== 100) {
        \http_response_code(400);
        return;
    }
    $checksum = 0;
    foreach ($data->items as $item) {
        if (!\is_object($item) || !isset($item->id) || (!\is_int($item->id) && !\is_float($item->id))
            || !\is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
            || \floor($item->id) !== (float) $item->id) {
            \http_response_code(400);
            return;
        }
        $checksum += (int) $item->id;
    }
    \header('Content-Type: application/json');
    echo \json_encode(['count' => \count($data->items), 'checksum' => $checksum]);
});

Router::post('/upload', function () {
    $contentType = $_SERVER['CONTENT_TYPE'] ?? '';
    $type = \strtolower(\trim(\explode(';', $contentType, 2)[0]));
    if ($type !== 'multipart/form-data') {
        \http_response_code(415);
        return;
    }
    $requestUri = $_SERVER['REQUEST_URI'] ?? '';
    $query = ($pos = \strpos($requestUri, '?')) === false ? '' : \substr($requestUri, $pos + 1);
    if ($query !== '') {
        \http_response_code(400);
        return;
    }
    // Validate the multipart boundary parameter against RFC 2046 bchars.
    if (!\preg_match('/;\s*boundary\s*=\s*(?:"([^"]*)"|([^;]*))/i', $contentType, $matches)) {
        \http_response_code(400);
        return;
    }
    $boundary = $matches[1] !== '' ? $matches[1] : \trim($matches[2] ?? '');
    if ($boundary === '' || \str_ends_with($boundary, ' ')
        || !\preg_match('/\A[0-9A-Za-z\'()+_,.\/:=? -]+\z/D', $boundary)) {
        \http_response_code(400);
        return;
    }
    $file = $_FILES['file'] ?? null;
    // A text field named "file" must not stand in for the uploaded file.
    if (!\is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK
        || ($file['name'] ?? '') === '' || isset($_POST['file'])) {
        \http_response_code(400);
        return;
    }
    $stream = \fopen($file['tmp_name'], 'rb');
    $hash = \hash_init('sha256');
    $first = null;
    $last = null;
    while (!\feof($stream)) {
        $chunk = \fread($stream, 65536);
        if ($chunk !== false && $chunk !== '') {
            $first ??= \ord($chunk[0]);
            $last = \ord($chunk[\strlen($chunk) - 1]);
            \hash_update($hash, $chunk);
        }
    }
    \fclose($stream);
    \header('Content-Type: application/json');
    echo \json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => \hash_final($hash)]);
});

Router::addCallableRoute('{page}', function ($page) {
    \http_response_code(404);
});
