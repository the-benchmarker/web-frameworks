<?php

require '../vendor/autoload.php';

$f3 = Base::instance();

// The single selected file part named "file" of a multipart body, null when the
// body is malformed, a text field supplies "file", or more than one file part is
// selected. Parts with filename="" are unselected inputs and are ignored.
$singleFilePart = function (string $body, string $boundary): ?array {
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
};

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
    function ($f3) use ($singleFilePart) {
        $content_type = $_SERVER['CONTENT_TYPE'] ?? '';
        if ('multipart/form-data' !== strtolower(trim(explode(';', $content_type, 2)[0]))) {
            http_response_code(415);
            echo '';
            return;
        }
        if ($f3->get('QUERY') !== '') {
            http_response_code(400);
            echo '';
            return;
        }
        $boundary = null;
        foreach (array_slice(explode(';', $content_type), 1) as $parameter) {
            $pair = explode('=', $parameter, 2);
            if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
                $boundary = trim($pair[1]);
                if (strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"')) {
                    $boundary = substr($boundary, 1, -1);
                }
                break;
            }
        }
        // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space.
        if (null === $boundary || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?-](?:[0-9A-Za-z'()+_,.\/:? -]{0,68}[0-9A-Za-z'()+_,.\/:?-])?\z/", $boundary)) {
            http_response_code(400);
            echo '';
            return;
        }
        // PHP's multipart parser keeps only the last part of a repeated name and
        // accepts truncated bodies, so /upload reads the raw body instead.
        $file = $singleFilePart((string)$f3->get('BODY'), $boundary);
        if (null === $file) {
            http_response_code(400);
            echo '';
            return;
        }
        $contents = $file['contents'];
        $size = strlen($contents);
        header('Content-Type: application/json');
        echo json_encode([
            'first_byte' => 0 === $size ? null : ord($contents[0]),
            'last_byte' => 0 === $size ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }
);

$f3->run();
