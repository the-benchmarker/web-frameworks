<?php

use Ubiquity\controllers\Router;

/**
 * **************************
 * Ubiquity micro application
 * **************************
 */

Router::get('_default', function () {
    echo '';
});

Router::get('/user/{id}', function ($id) {
    // The path arrives percent-decoded through the nginx rewrite.
    if (!\preg_match('/\A[0-9]{8}\z/D', $id)) {
        \http_response_code(400);
        return;
    }
    \header('Content-Type: application/json');
    echo \json_encode(['id' => $id]);
});

Router::post('/user', function () {
    echo '';
});

Router::get('/serialization', function () {
    // REQUEST_URI keeps the original, unmodified query string.
    $requestUri = $_SERVER['REQUEST_URI'] ?? '';
    $query = ($pos = \strpos($requestUri, '?')) === false ? '' : \substr($requestUri, $pos + 1);
    $parts = \explode('&', $query);
    if (\count($parts) !== 1) {
        \http_response_code(400);
        return;
    }
    $pair = \explode('=', $parts[0], 2);
    $name = \urldecode($pair[0]);
    $seed = isset($pair[1]) ? \urldecode($pair[1]) : '';
    if ($name !== 'seed' || !\preg_match('/\A[a-z]{8}\z/D', $seed)) {
        \http_response_code(400);
        return;
    }
    \header('Content-Type: application/json');
    echo \json_encode(\array_fill(0, 100, ['seed' => $seed]));
});

Router::post('/deserialization', function () {
    $contentType = $_SERVER['CONTENT_TYPE'] ?? '';
    $type = \strtolower(\trim(\explode(';', $contentType, 2)[0]));
    if (!\in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
        && !\preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
        \http_response_code(415);
        return;
    }
    $requestUri = $_SERVER['REQUEST_URI'] ?? '';
    $query = ($pos = \strpos($requestUri, '?')) === false ? '' : \substr($requestUri, $pos + 1);
    if ($query !== '') {
        \http_response_code(400);
        return;
    }
    try {
        $data = \json_decode(\file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
    } catch (\JsonException $error) {
        \http_response_code(400);
        return;
    }
    if (!\is_object($data) || !isset($data->items) || !\is_array($data->items) || \count($data->items) !== 100) {
        \http_response_code(400);
        return;
    }
    $checksum = 0;
    foreach ($data->items as $item) {
        if (!\is_object($item) || !isset($item->id) || (!\is_int($item->id) && !\is_float($item->id))
            || !\is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
            || \floor($item->id) !== (float) $item->id) {
            \http_response_code(400);
            return;
        }
        $checksum += (int) $item->id;
    }
    \header('Content-Type: application/json');
    echo \json_encode(['count' => \count($data->items), 'checksum' => $checksum]);
});

Router::post('/upload', function () {
    $contentType = $_SERVER['CONTENT_TYPE'] ?? '';
    $type = \strtolower(\trim(\explode(';', $contentType, 2)[0]));
    if ($type !== 'multipart/form-data') {
        \http_response_code(415);
        return;
    }
    $boundary = null;
    foreach (\array_slice(\explode(';', $contentType), 1) as $parameter) {
        $pair = \explode('=', $parameter, 2);
        if (\count($pair) === 2 && \strtolower(\trim($pair[0])) === 'boundary') {
            $boundary = \trim($pair[1]);
            if (\strlen($boundary) >= 2 && $boundary[0] === '"' && \str_ends_with($boundary, '"')) {
                $boundary = \substr($boundary, 1, -1);
            }
            break;
        }
    }
    // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space.
    if ($boundary === null
        || !\preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
        \http_response_code(400);
        return;
    }
    $requestUri = $_SERVER['REQUEST_URI'] ?? '';
    $query = ($pos = \strpos($requestUri, '?')) === false ? '' : \substr($requestUri, $pos + 1);
    // A query parameter cannot supply the file, but unrelated query parameters are allowed.
    foreach (\explode('&', $query) as $part) {
        $pair = \explode('=', $part, 2);
        if (\urldecode($pair[0]) === 'file') {
            \http_response_code(400);
            return;
        }
    }
    // The single selected file part named "file" of a multipart body, null when the
    // body is malformed, a text field supplies "file", or more than one file part is
    // selected. Parts with filename="" are unselected inputs and are ignored.
    $singleFilePart = function (string $body, string $boundary): ?array {
        $delimiter = "\r\n--".$boundary;
        // The first delimiter opens the body, so it has no leading CRLF.
        $position = \str_starts_with($body, '--'.$boundary) ? -2 : \strpos($body, $delimiter);
        $file = null;

        while ($position !== false) {
            $position += \strlen($delimiter);
            if (\substr($body, $position, 2) === '--') {
                return $file;
            }
            if (\substr($body, $position, 2) !== "\r\n") {
                return null;
            }
            $headersEnd = \strpos($body, "\r\n\r\n", $position);
            $next = \strpos($body, $delimiter, $position);
            if ($headersEnd === false || $next === false || $next < $headersEnd) {
                return null;
            }
            $headers = \substr($body, $position + 2, $headersEnd - $position - 2);
            if (!\preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                return null;
            }
            // Other form fields are irrelevant, only parts named "file" are examined.
            if (\preg_match('/\bname="file"/i', $headers)) {
                if (!\preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
                    return null; // a text field cannot supply the file
                }
                if ($match[1] !== '') {
                    if ($file !== null) {
                        return null; // a repeated selected file part
                    }
                    $file = [
                        'filename' => $match[1],
                        'contents' => \substr($body, $headersEnd + 4, $next - $headersEnd - 4),
                    ];
                }
            }
            $position = $next;
        }

        return null; // missing or malformed closing delimiter
    };
    // PHP's own multipart parser drops unselected parts and keeps only the last part
    // of a repeated name, so enable_post_data_reading is off (see config.yaml) and
    // the raw body is checked here.
    $file = $singleFilePart((string) \file_get_contents('php://input'), $boundary);
    if ($file === null) {
        \http_response_code(400);
        return;
    }
    $contents = $file['contents'];
    $size = \strlen($contents);
    \header('Content-Type: application/json');
    echo \json_encode([
        'first_byte' => $size === 0 ? null : \ord($contents[0]),
        'last_byte' => $size === 0 ? null : \ord($contents[$size - 1]),
        'checksum' => \hash('sha256', $contents),
    ]);
});

Router::addCallableRoute('{page}', function ($page) {
    \http_response_code(404);
});
