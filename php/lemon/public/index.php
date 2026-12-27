<?php

use Lemon\Kernel\Application;
use Lemon\Http\Request;
use Lemon\Http\Responses\EmptyResponse;
use Lemon\Protection\Middlwares\Csrf;
use Lemon\ResponseFactory;
use Lemon\Route;

require __DIR__.'/../vendor/autoload.php';

Application::init(__DIR__);

Route::get('/', function () {
    return '';
});

Route::get('/user/{id}', function (Request $request, $id) {
    $id = urldecode($id); // route parameters are not decoded
    if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
        return new EmptyResponse('', 400);
    }

    return ['id' => $id]; // arrays are sent as a JSON response
});

Route::post('/user', function () {
    return '';
})->exclude(Csrf::class); // Since Lemon by default checks csrf, we have to manualy disable it.

Route::get('/serialization', function (Request $request) {
    // Validate the raw query string to detect repeated or encoded parameter names
    $parts = explode('&', $request->query);
    if (1 !== count($parts)) {
        return new EmptyResponse('', 400);
    }
    $pair = explode('=', $parts[0], 2);
    $name = urldecode($pair[0]);
    $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
    if ('seed' !== $name || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
        return new EmptyResponse('', 400);
    }

    return array_fill(0, 100, ['seed' => $seed]);
});

Route::post('/deserialization', function (Request $request) {
    $type = strtolower(trim(explode(';', (string) $request->header('Content-Type'), 2)[0]));
    if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
        && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
        return new EmptyResponse('', 415);
    }
    if ('' !== $request->query) {
        return new EmptyResponse('', 400);
    }
    try {
        $data = json_decode($request->body, false, 512, JSON_THROW_ON_ERROR);
    } catch (JsonException $e) {
        return new EmptyResponse('', 400);
    }
    if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
        return new EmptyResponse('', 400);
    }
    $checksum = 0;
    foreach ($data->items as $item) {
        if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
            || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
            || floor($item->id) !== (float) $item->id) {
            return new EmptyResponse('', 400);
        }
        $checksum += (int) $item->id;
    }

    return ['count' => count($data->items), 'checksum' => $checksum];
})->exclude(Csrf::class);

Route::post('/upload', function (Request $request) {
    $contentType = (string) $request->header('Content-Type');
    if ('multipart/form-data' !== strtolower(trim(explode(';', $contentType, 2)[0]))) {
        return new EmptyResponse('', 415);
    }
    if ('' !== $request->query) {
        return new EmptyResponse('', 400);
    }
    // RFC 2046 boundary: 1-70 characters from a restricted set
    $boundary = null;
    foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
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
        return new EmptyResponse('', 400);
    }
    $file = $request->file('file');
    if (null === $file || UPLOAD_ERR_OK !== $file->error || '' === $file->name) {
        return new EmptyResponse('', 400);
    }
    if (isset($_POST['file'])) { // a text field cannot supply the file
        return new EmptyResponse('', 400);
    }
    $stream = fopen($file->tmp_path, 'rb');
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

    return ['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)];
})->exclude(Csrf::class);
