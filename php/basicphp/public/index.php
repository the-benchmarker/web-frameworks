<?php

require_once __DIR__ . '/../Basic.php'; // BasicPHP class library

/*
|--------------------------------------------------------------------------
| Routing
|--------------------------------------------------------------------------
*/

Basic::route('GET', '/', function () {
    Basic::apiResponse(200, '');
});
Basic::route('POST', '/user', function () {
    Basic::apiResponse(200, '');
});
Basic::route('GET', '/user/(:any)', function () {
    $id = urldecode(Basic::segment(2)); // route segments are not decoded
    if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
        Basic::apiResponse(400);
    }
    Basic::apiResponse(200, ['id' => $id], 'application/json');
});
Basic::route('GET', '/serialization', function () {
    // Validate the raw query string to detect repeated or encoded parameter names
    $parts = explode('&', $_SERVER['QUERY_STRING'] ?? '');
    if (count($parts) !== 1) {
        Basic::apiResponse(400);
    }
    $pair = explode('=', $parts[0], 2);
    $name = urldecode($pair[0]);
    $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
    if ($name !== 'seed' || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
        Basic::apiResponse(400);
    }
    Basic::apiResponse(200, array_fill(0, 100, ['seed' => $seed]), 'application/json');
});
Basic::route('POST', '/deserialization', function () {
    $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
    if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
        && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
        Basic::apiResponse(415);
    }
    if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
        Basic::apiResponse(400);
    }
    try {
        $data = json_decode(file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
    } catch (JsonException $error) {
        Basic::apiResponse(400);
    }
    if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
        Basic::apiResponse(400);
    }
    $checksum = 0;
    foreach ($data->items as $item) {
        if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
            || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
            || floor($item->id) !== (float) $item->id) {
            Basic::apiResponse(400);
        }
        $checksum += (int) $item->id;
    }
    Basic::apiResponse(200, ['count' => count($data->items), 'checksum' => $checksum], 'application/json');
});
Basic::route('POST', '/upload', function () {
    $content_type = $_SERVER['CONTENT_TYPE'] ?? '';
    if ('multipart/form-data' !== strtolower(trim(explode(';', $content_type, 2)[0]))) {
        Basic::apiResponse(415);
    }
    if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
        Basic::apiResponse(400);
    }
    // RFC 2046 boundary: 1-70 characters from a restricted set
    $boundary = null;
    foreach (array_slice(explode(';', $content_type), 1) as $parameter) {
        $pair = explode('=', $parameter, 2);
        if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
            $boundary = trim($pair[1]);
            if (str_starts_with($boundary, '"')) {
                $boundary = substr($boundary, 1, -1);
            }
            break;
        }
    }
    if (null === $boundary || ! preg_match('/\A[A-Za-z0-9\'()+_,.\/:=? -]{1,70}\z/D', $boundary)) {
        Basic::apiResponse(400);
    }
    $file = $_FILES['file'] ?? null;
    if (! is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK
        || ($file['name'] ?? '') === '' || ! is_uploaded_file($file['tmp_name'] ?? '')) {
        Basic::apiResponse(400);
    }
    if (isset($_POST['file'])) { // a text field cannot supply the file
        Basic::apiResponse(400);
    }
    $stream = fopen($file['tmp_name'], 'rb');
    $hash = hash_init('sha256');
    $first = null;
    $last = null;
    while (! feof($stream)) {
        $chunk = fread($stream, 65536);
        if ($chunk !== false && $chunk !== '') {
            $first ??= ord($chunk[0]);
            $last = ord($chunk[strlen($chunk) - 1]);
            hash_update($hash, $chunk);
        }
    }
    fclose($stream);
    Basic::apiResponse(200, ['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)], 'application/json');
});

Basic::apiResponse(404); // Error 404
