<?php
require __DIR__ . '/../vendor/autoload.php';

use Framework\HTTP\Response;
use Framework\MVC\App;
use Framework\Routing\RouteCollection;
use Framework\Routing\Router;

$json = static function (array $data, int $status = 200): Response {
    return (new Response())->setStatus($status)->setJson($data);
};

$empty = static function (int $status = 200): Response {
    return (new Response())->setStatus($status)->setBody('');
};

(new App([
    'router' => [
        'default' => [
            'callback' => function (Router $router) use ($json, $empty) {
                $router->serve(null, function (RouteCollection $routes) use ($json, $empty) {
                    $routes->get('/', fn () => $empty());
                    $routes->get('/user/{string}', function ($args) use ($json, $empty) {
                        $id = $args[0];
                        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
                            return $empty(400);
                        }
                        return $json(['id' => $id]);
                    });
                    $routes->post('/user', fn () => $empty());
                    $routes->get('/serialization', function () use ($json, $empty) {
                        $query = $_SERVER['QUERY_STRING'] ?? '';
                        $parts = explode('&', $query);
                        if (count($parts) !== 1) {
                            return $empty(400);
                        }
                        $pair = explode('=', $parts[0], 2);
                        $name = urldecode($pair[0]);
                        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
                        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
                            return $empty(400);
                        }
                        return $json(array_fill(0, 100, ['seed' => $seed]));
                    });
                    $routes->post('/deserialization', function () use ($json, $empty) {
                        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
                        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
                            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
                            return $empty(415);
                        }
                        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
                            return $empty(400);
                        }
                        try {
                            $data = json_decode(file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
                        } catch (JsonException $error) {
                            return $empty(400);
                        }
                        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
                            return $empty(400);
                        }
                        $checksum = 0;
                        foreach ($data->items as $item) {
                            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                                || floor($item->id) !== (float) $item->id) {
                                return $empty(400);
                            }
                            $checksum += (int) $item->id;
                        }
                        return $json(['count' => count($data->items), 'checksum' => $checksum]);
                    });
                    $routes->post('/upload', function () use ($json, $empty) {
                        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
                        if ($type !== 'multipart/form-data') {
                            return $empty(415);
                        }
                        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
                            return $empty(400);
                        }
                        $file = $_FILES['file'] ?? null;
                        if ($file === null || !isset($file['name']) || $file['name'] === '' || $file['error'] !== UPLOAD_ERR_OK) {
                            return $empty(400);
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
                        return $json(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
                    });
                });
            },
        ],
    ],
]))->runHttp();
