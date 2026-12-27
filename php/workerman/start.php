<?php

require_once __DIR__ . '/vendor/autoload.php';

use Workerman\Worker;
use Workerman\Protocols\Http\Response;

$worker = new Worker('http://0.0.0.0:3000');
$worker->count = shell_exec('nproc') ?: 32;
$worker->reusePort = true;

/**
 * Creates a response with the Date header required by the benchmark contract
 * (Workerman does not add one itself).
 */
function respond(int $status = 200, array $headers = [], string $body = ''): Response
{
    $headers['Date'] = gmdate('D, d M Y H:i:s') . ' GMT';

    return new Response($status, $headers, $body);
}

function jsonResponse(array $data): Response
{
    return respond(200, ['Content-Type' => 'application/json'], json_encode($data, JSON_THROW_ON_ERROR));
}

/**
 * Validates the boundary parameter of a multipart Content-Type header.
 */
function validBoundary(string $contentType): bool
{
    if (preg_match('/;\s*boundary\s*=\s*"([^"]*)"/i', $contentType, $matches)) {
        $boundary = $matches[1];
    } elseif (preg_match('/;\s*boundary\s*=\s*([^;\s]*)/i', $contentType, $matches)) {
        $boundary = $matches[1];
    } else {
        return false;
    }

    return $boundary !== '' && strlen($boundary) <= 70
        && preg_match('/\A[0-9A-Za-z\'()+_,\/.=:? -]+\z/D', $boundary) === 1
        && !str_ends_with($boundary, ' ');
}

$worker->onMessage = static function ($connection, $request) {
    $method = $request->method();
    $path = $request->path();

    if ($method === 'GET' && $path === '/') {
        $connection->send(respond());
        return;
    }
    if ($method === 'POST' && $path === '/user') {
        $connection->send(respond());
        return;
    }
    if ($method === 'GET' && str_starts_with($path, '/user/')) {
        $id = rawurldecode(substr($path, 6));
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            $connection->send(respond(400));
            return;
        }
        $connection->send(jsonResponse(['id' => $id]));
        return;
    }
    if ($method === 'GET' && $path === '/serialization') {
        // Validate the raw query string to detect repeated or
        // percent-encoded parameter names before they are collapsed.
        $parts = explode('&', $request->queryString());
        if (count($parts) !== 1) {
            $connection->send(respond(400));
            return;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            $connection->send(respond(400));
            return;
        }
        $connection->send(jsonResponse(array_fill(0, 100, ['seed' => $seed])));
        return;
    }
    if ($method === 'POST' && $path === '/deserialization') {
        $contentType = (string)$request->header('content-type', '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            $connection->send(respond(415));
            return;
        }
        if ($request->queryString() !== '') {
            $connection->send(respond(400));
            return;
        }
        try {
            $data = json_decode($request->rawBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            $connection->send(respond(400));
            return;
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            $connection->send(respond(400));
            return;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                $connection->send(respond(400));
                return;
            }
            $checksum += (int)$item->id;
        }
        $connection->send(jsonResponse(['count' => count($data->items), 'checksum' => $checksum]));
        return;
    }
    if ($method === 'POST' && $path === '/upload') {
        $contentType = (string)$request->header('content-type', '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            $connection->send(respond(415));
            return;
        }
        if (!validBoundary($contentType)) {
            $connection->send(respond(400));
            return;
        }
        if ($request->queryString() !== '') {
            $connection->send(respond(400));
            return;
        }
        $file = $request->file('file');
        $post = (array)$request->post();
        if (!is_array($file) || !isset($file['tmp_name']) || !is_string($file['tmp_name']) || $file['tmp_name'] === ''
            || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK || ($file['name'] ?? '') === ''
            || array_key_exists('file', $post)) {
            if (is_array($file) && isset($file['tmp_name']) && is_string($file['tmp_name']) && $file['tmp_name'] !== '') {
                @unlink($file['tmp_name']);
            }
            $connection->send(respond(400));
            return;
        }
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        $stream = fopen($file['tmp_name'], 'rb');
        while (!feof($stream)) {
            $chunk = fread($stream, 65536);
            if ($chunk === false || $chunk === '') {
                break;
            }
            $first ??= ord($chunk[0]);
            $last = ord($chunk[strlen($chunk) - 1]);
            hash_update($hash, $chunk);
        }
        fclose($stream);
        // Clean up the temporary upload file.
        @unlink($file['tmp_name']);
        $connection->send(jsonResponse(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]));
        return;
    }
    $connection->send(respond(404));
};

Worker::$logFile = '/dev/null';
Worker::runAll();
