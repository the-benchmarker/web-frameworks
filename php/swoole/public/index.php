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
    // Swoole consumes a multipart body while parsing it into post/files,
    // which leaves rawContent() empty; /upload reads the raw body.
    'http_parse_post'   => false,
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
 * The single selected file part named "file" of a multipart body, null when the
 * body is malformed, a text field supplies "file", or more than one file part is
 * selected. Parts with filename="" are unselected inputs and are ignored.
 */
function singleFilePart(string $body, string $boundary): ?array
{
    $delimiter = "\r\n--" . $boundary;
    // The first delimiter opens the body, so it has no leading CRLF.
    $position = str_starts_with($body, '--' . $boundary) ? -2 : strpos($body, $delimiter);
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
            errorResponse($response, 400);
            return;
        }
        // A query parameter cannot supply the file, but unrelated query parameters are allowed.
        foreach (explode('&', $query) as $part) {
            $pair = explode('=', $part, 2);
            if (urldecode($pair[0]) === 'file') {
                errorResponse($response, 400);
                return;
            }
        }
        // The framework file API keeps only the last part of a repeated name and drops
        // unselected parts, so the raw body is checked here.
        $file = singleFilePart((string)$request->rawContent(), $boundary);
        if ($file === null) {
            errorResponse($response, 400);
            return;
        }
        $contents = $file['contents'];
        $size = strlen($contents);
        jsonResponse($response, [
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
        return;
    }
    errorResponse($response, 404);
});

$server->start();
