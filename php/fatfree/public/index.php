<?php

require '../vendor/autoload.php';

$f3 = Base::instance();

// The position just past a delimiter line that begins with '--'.$boundary at
// $position, or null when those bytes are delimiter-like content rather than a
// real delimiter. A part delimiter is followed by optional transport padding and
// CRLF; the closing delimiter is followed by '--', optional padding, and then the
// end of the body or a final CRLF. Anything else is trailing garbage.
// Returns array('part'|'close', end position) or null.
$delimiterLine = function (string $body, int $position): ?array {
    $length = strlen($body);
    while ($position < $length && (' ' === $body[$position] || "\t" === $body[$position])) {
        $position++; // transport padding
    }
    if ('--' === substr($body, $position, 2)) {
        $position += 2;
        while ($position < $length && (' ' === $body[$position] || "\t" === $body[$position])) {
            $position++;
        }
        if ($position === $length || ($position + 2 === $length && "\r\n" === substr($body, $position, 2))) {
            return ['close', $position === $length ? $position : $position + 2];
        }
        return null; // trailing garbage after the closing delimiter
    }
    if ("\r\n" === substr($body, $position, 2)) {
        return ['part', $position + 2];
    }
    return null; // delimiter-like bytes inside the content
};

// The position of the '--' opening the next real delimiter line at or after
// $offset, skipping delimiter-like bytes inside the content, or null when the
// body has no further delimiter.
$nextDelimiter = function (string $body, string $delimiter, int $offset) use ($delimiterLine): ?int {
    while (false !== ($position = strpos($body, "\r\n" . $delimiter, $offset))) {
        if (null !== $delimiterLine($body, $position + 2 + strlen($delimiter))) {
            return $position + 2;
        }
        $offset = $position + 1;
    }
    return null;
};

// The single selected file part named "file" of a multipart body, null when the
// body is malformed, a text field supplies "file", or more than one file part is
// selected. Parts with filename="" are unselected inputs and are ignored.
$singleFilePart = function (string $body, string $boundary) use ($delimiterLine, $nextDelimiter): ?array {
    $delimiter = '--' . $boundary;
    $file = null;

    // The body opens with the first delimiter, possibly after a preamble.
    $position = str_starts_with($body, $delimiter) ? 0 : strpos($body, "\r\n" . $delimiter);
    if (false === $position) {
        return null;
    }
    if ($position > 0) {
        $position += 2; // skip the CRLF preceding the delimiter
    }

    while (true) {
        $line = $delimiterLine($body, $position + strlen($delimiter));
        if (null === $line) {
            // Delimiter-like bytes in the content, not a real delimiter line.
            $next = strpos($body, "\r\n" . $delimiter, $position + 1);
            if (false === $next) {
                return null;
            }
            $position = $next + 2;
            continue;
        }
        [$type, $contentStart] = $line;
        if ('close' === $type) {
            return $file;
        }
        $headersEnd = strpos($body, "\r\n\r\n", $contentStart);
        if (false === $headersEnd) {
            return null; // truncated part headers
        }
        $headers = substr($body, $contentStart, $headersEnd - $contentStart);
        if (!preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
            return null;
        }
        $next = $nextDelimiter($body, $delimiter, $headersEnd + 4);
        if (null === $next) {
            return null; // missing closing delimiter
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
                // The CRLF preceding the next delimiter is not part of the content.
                $file = [
                    'filename' => $match[1],
                    'contents' => substr($body, $headersEnd + 4, $next - 2 - ($headersEnd + 4)),
                ];
            }
        }
        $position = $next;
    }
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
        $id = urldecode($f3->get('PARAMS.id'));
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
        // A query parameter cannot supply the file, but unrelated query parameters
        // are allowed; the file is read from the raw body only.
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
        if (null === $boundary || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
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
