<?php

require '../vendor/autoload.php';

Flight::route(
    'GET /',
    function () {
        echo '';
    }
);

Flight::route(
    'GET /user/@id',
    function ($id) {
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            Flight::response()->status = 400;
            echo '';
            return;
        }
        Flight::response()->json(['id' => $id]);
    }
);

Flight::route(
    'POST /user',
    function () {
        echo '';
    }
);

Flight::route(
    'GET /serialization',
    function () {
        $query = $_SERVER['QUERY_STRING'] ?? '';
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            Flight::response()->status = 400;
            echo '';
            return;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            Flight::response()->status = 400;
            echo '';
            return;
        }
        Flight::response()->json(array_fill(0, 100, ['seed' => $seed]));
    }
);

Flight::route(
    'POST /deserialization',
    function () {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            Flight::response()->status = 415;
            echo '';
            return;
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            Flight::response()->status = 400;
            echo '';
            return;
        }
        try {
            $data = json_decode(file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $error) {
            Flight::response()->status = 400;
            echo '';
            return;
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            Flight::response()->status = 400;
            echo '';
            return;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                Flight::response()->status = 400;
                echo '';
                return;
            }
            $checksum += (int) $item->id;
        }
        Flight::response()->json(['count' => count($data->items), 'checksum' => $checksum]);
    }
);

Flight::route(
    'POST /upload',
    function () {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if ($type !== 'multipart/form-data') {
            Flight::response()->status = 415;
            echo '';
            return;
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            Flight::response()->status = 400;
            echo '';
            return;
        }
        $files = Flight::request()->files;
        $file = $files['file'] ?? null;
        if ($file === null || !isset($file['name']) || $file['name'] === '' || $file['error'] !== UPLOAD_ERR_OK) {
            Flight::response()->status = 400;
            echo '';
            return;
        }
        $stream = fopen($file['tmp_name'], 'rb');
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        while (!feof($stream)) {
            $chunk = fread($stream, 65536);
            if ($chunk !== false && $chunk !== '') {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }
        fclose($stream);
        Flight::response()->json(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }
);

Flight::start();
