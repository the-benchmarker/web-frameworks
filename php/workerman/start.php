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
 * The boundary parameter of a multipart Content-Type header, null when it is
 * missing or not a valid RFC 2046 boundary: 1-70 bchars, no trailing space.
 */
function boundaryFromType(string $contentType): ?string
{
    $boundary = null;
    foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
        $pair = explode('=', $parameter, 2);
        if (count($pair) === 2 && strtolower(trim($pair[0])) === 'boundary') {
            $boundary = trim($pair[1]);
            if (strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"')) {
                $boundary = substr($boundary, 1, -1);
            }
            break;
        }
    }
    // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space.
    if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
        return null;
    }

    return $boundary;
}

/**
 * The only selected file part of the "file" field, null for a malformed body,
 * a text "file" field, or anything but exactly one selected file.
 */
function singleFilePart(string $body, string $boundary): ?array
{
    $delimiter = "\r\n--".$boundary;
    $position = str_starts_with($body, '--'.$boundary) ? -2 : strpos($body, $delimiter);
    $file = null;

    while ($position !== false) {
        $position += strlen($delimiter);
        if (substr($body, $position, 2) === '--') {
            return $file;
        }
        if (substr($body, $position, 2) !== "\r\n") {
            return null;
        }
        $headersEnd = strpos($body, "\r\n\r\n", $position);
        $next = strpos($body, $delimiter, $position);
        if ($headersEnd === false || $next === false || $next < $headersEnd) {
            return null;
        }
        $headers = substr($body, $position + 2, $headersEnd - $position - 2);
        if (!preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
            return null;
        }
        // Other form fields are irrelevant, only parts named "file" are examined.
        if (preg_match('/\bname="file"/i', $headers)) {
            if (!preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
                return null; // a text field cannot supply the file
            }
            if ($match[1] !== '') {
                if ($file !== null) {
                    return null; // a repeated selected file part
                }
                $file = [
                    'filename' => $match[1],
                    'contents' => substr($body, $headersEnd + 4, $next - $headersEnd - 4),
                ];
            }
        }
        $position = $next;
    }

    return null; // missing or malformed closing delimiter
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
        $boundary = boundaryFromType($contentType);
        if ($boundary === null) {
            $connection->send(respond(400));
            return;
        }
        // A query parameter cannot supply the file, but unrelated query parameters are allowed.
        foreach (explode('&', $request->queryString()) as $part) {
            $pair = explode('=', $part, 2);
            if (urldecode($pair[0]) === 'file') {
                $connection->send(respond(400));
                return;
            }
        }
        // PHP's multipart parser keeps only the last part of a repeated name and
        // accepts truncated bodies, so the raw body is validated here instead.
        $file = singleFilePart($request->rawBody(), $boundary);
        if ($file === null) {
            $connection->send(respond(400));
            return;
        }
        $contents = $file['contents'];
        $size = strlen($contents);
        $connection->send(jsonResponse([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]));
        return;
    }
    $connection->send(respond(404));
};

Worker::$logFile = '/dev/null';
Worker::runAll();
