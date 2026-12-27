<?php

use BearFramework\App;

require '../vendor/autoload.php';

$app = new App();

$error = function (int $code): App\Response {
    $response = new App\Response('');
    $response->statusCode = $code;
    return $response;
};

$app->routes
    ->add('/', function () {
        return new App\Response('');
    })
    ->add('POST /user', function () {
        return new App\Response('');
    })
    ->add('/user/?', function (App\Request $request) use ($error) {
        $id = $request->path->getSegment(1); // path segments are percent-decoded
        if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $error(400);
        }

        return new App\Response\JSON(json_encode(['id' => $id]));
    })
    ->add('/serialization', function () use ($error) {
        // Validate the raw query string to detect repeated or encoded parameter names
        $parts = explode('&', $_SERVER['QUERY_STRING'] ?? '');
        if (count($parts) !== 1) {
            return $error(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $error(400);
        }

        return new App\Response\JSON(json_encode(array_fill(0, 100, ['seed' => $seed])));
    })
    ->add('POST /deserialization', function () use ($error) {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $error(415);
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return $error(400);
        }
        try {
            $data = json_decode(file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $e) {
            return $error(400);
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return $error(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $error(400);
            }
            $checksum += (int) $item->id;
        }

        return new App\Response\JSON(json_encode(['count' => count($data->items), 'checksum' => $checksum]));
    })
    ->add('POST /upload', function (App\Request $request) use ($error) {
        $content_type = $_SERVER['CONTENT_TYPE'] ?? '';
        if ('multipart/form-data' !== strtolower(trim(explode(';', $content_type, 2)[0]))) {
            return $error(415);
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return $error(400);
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
            return $error(400);
        }
        $file = $request->formData->getFile('file');
        if (null === $file || isset($_POST['file'])) { // a text field cannot supply the file
            return $error(400);
        }
        $stream = fopen($file->filename, 'rb');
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

        return new App\Response\JSON(json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]));
    });

$app->run();
