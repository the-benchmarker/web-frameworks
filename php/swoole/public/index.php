<?php

use Swoole\Http\Server;
use Swoole\Http\Request;
use Swoole\Http\Response;

$server = new Server('0.0.0.0', 3000, SWOOLE_BASE);
$server->set([
    'log_file' => '/dev/null',
    'log_level' => SWOOLE_LOG_ERROR,
    'worker_num'        => swoole_cpu_num(),
    'enable_reuse_port' => true,
    'http_compression'  => false,
    'enable_coroutine'  => false,
]);

/**
 * Swoole adds the Date header to every response itself.
 */
function jsonResponse(Response $response, array $data): void
{
    $response->header('Content-Type', 'application/json');
    $response->end(json_encode($data, JSON_THROW_ON_ERROR));
}

function errorResponse(Response $response, int $status): void
{
    $response->status($status);
    $response->end('');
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

$server->on('request', function (Request $request, Response $response) {
    $method = strtoupper($request->server['request_method'] ?? 'GET');
    $path = $request->server['path_info'] ?? '/';
    $query = $request->server['query_string'] ?? '';

    if ($method === 'GET' && $path === '/') {
        $response->end('');
        return;
    }
    if ($method === 'POST' && $path === '/user') {
        $response->end('');
        return;
    }
    if ($method === 'GET' && str_starts_with($path, '/user/')) {
        $id = rawurldecode(substr($path, 6));
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            errorResponse($response, 400);
            return;
        }
        jsonResponse($response, ['id' => $id]);
        return;
    }
    if ($method === 'GET' && $path === '/serialization') {
        // Validate the raw query string to detect repeated or
        // percent-encoded parameter names before they are collapsed.
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            errorResponse($response, 400);
            return;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            errorResponse($response, 400);
            return;
        }
        jsonResponse($response, array_fill(0, 100, ['seed' => $seed]));
        return;
    }
    if ($method === 'POST' && $path === '/deserialization') {
        $contentType = (string)($request->header['content-type'] ?? '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            errorResponse($response, 415);
            return;
        }
        if ($query !== '') {
            errorResponse($response, 400);
            return;
        }
        try {
            $data = json_decode($request->rawContent(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            errorResponse($response, 400);
            return;
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            errorResponse($response, 400);
            return;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                errorResponse($response, 400);
                return;
            }
            $checksum += (int)$item->id;
        }
        jsonResponse($response, ['count' => count($data->items), 'checksum' => $checksum]);
        return;
    }
    if ($method === 'POST' && $path === '/upload') {
        $contentType = (string)($request->header['content-type'] ?? '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            errorResponse($response, 415);
            return;
        }
        if (!validBoundary($contentType)) {
            errorResponse($response, 400);
            return;
        }
        if ($query !== '') {
            errorResponse($response, 400);
            return;
        }
        $file = $request->files['file'] ?? null;
        $post = (array)($request->post ?? []);
        if (!is_array($file) || !isset($file['tmp_name']) || !is_string($file['tmp_name']) || $file['tmp_name'] === ''
            || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK || ($file['name'] ?? '') === ''
            || array_key_exists('file', $post)) {
            if (is_array($file) && isset($file['tmp_name']) && is_string($file['tmp_name']) && $file['tmp_name'] !== '') {
                @unlink($file['tmp_name']);
            }
            errorResponse($response, 400);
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
        jsonResponse($response, ['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
        return;
    }
    errorResponse($response, 404);
});

$server->start();
