<?php

require '../vendor/autoload.php';

$f3 = Base::instance();

$f3->route(
    'GET /',
    function () {
        echo '';
    }
);

$f3->route(
    'GET /user/@id',
    function ($f3) {
        $id = $f3->get('PARAMS.id');
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            http_response_code(400);
            echo '';
            return;
        }
        header('Content-Type: application/json');
        echo json_encode(['id' => $id]);
    }
);

$f3->route(
    'POST /user',
    function () {
        echo '';
    }
);

$f3->route(
    'GET /serialization',
    function ($f3) {
        $query = $f3->get('QUERY');
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            http_response_code(400);
            echo '';
            return;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            http_response_code(400);
            echo '';
            return;
        }
        header('Content-Type: application/json');
        echo json_encode(array_fill(0, 100, ['seed' => $seed]));
    }
);

$f3->route(
    'POST /deserialization',
    function ($f3) {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            http_response_code(415);
            echo '';
            return;
        }
        if ($f3->get('QUERY') !== '') {
            http_response_code(400);
            echo '';
            return;
        }
        try {
            $data = json_decode($f3->get('BODY'), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $error) {
            http_response_code(400);
            echo '';
            return;
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            http_response_code(400);
            echo '';
            return;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                http_response_code(400);
                echo '';
                return;
            }
            $checksum += (int) $item->id;
        }
        header('Content-Type: application/json');
        echo json_encode(['count' => count($data->items), 'checksum' => $checksum]);
    }
);

$f3->route(
    'POST /upload',
    function ($f3) {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if ($type !== 'multipart/form-data') {
            http_response_code(415);
            echo '';
            return;
        }
        if ($f3->get('QUERY') !== '') {
            http_response_code(400);
            echo '';
            return;
        }
        $files = $f3->get('FILES');
        $file = $files['file'] ?? null;
        if ($file === null || !isset($file['name']) || $file['name'] === '' || $file['error'] !== UPLOAD_ERR_OK) {
            http_response_code(400);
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
        header('Content-Type: application/json');
        echo json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }
);

$f3->run();
