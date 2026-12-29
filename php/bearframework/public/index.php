<?php

use BearFramework\App;

require '../vendor/autoload.php';

$app = new App();

$error = function (int $code): App\Response {
    $response = new App\Response('');
    $response->statusCode = $code;
    return $response;
};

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
            // Closing delimiter: only optional CRLF may follow, no trailing garbage.
            $rest = substr($body, $position + 2);
            if ($rest !== '' && $rest !== "\r\n") {
                return null;
            }
            return $file;
        }
        if (substr($body, $position, 2) !== "\r\n") {
            return null;
        }
        $headersEnd = strpos($body, "\r\n\r\n", $position);
        if ($headersEnd === false) {
            return null;
        }
        // Find the next real delimiter, skipping delimiter-like bytes in content.
        $next = false;
        $searchPos = $position;
        while (($p = strpos($body, $delimiter, $searchPos)) !== false) {
            if ($p < $headersEnd) {
                return null;
            }
            $after = substr($body, $p + strlen($delimiter), 2);
            if ($after === "\r\n" || $after === '--') {
                $next = $p;
                break;
            }
            $searchPos = $p + 1;
        }
        if ($next === false) {
            return null;
        }
        $headers = substr($body, $position + 2, $headersEnd - $position - 2);
        if (! preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
            return null;
        }
        // Other form fields are irrelevant, only parts named "file" are examined.
        if (preg_match('/\bname="file"/i', $headers)) {
            if (! preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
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

$app->routes
    ->add('/', function () {
        return new App\Response('');
    })
    ->add('POST /user', function () {
        return new App\Response('');
    })
    ->add('/user/?', function (App\Request $request) use ($error) {
        $id = $request->path->getSegment(1); // path segments are percent-decoded
        if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $error(400);
        }

        return new App\Response\JSON(json_encode(['id' => $id]));
    })
    ->add('/serialization', function () use ($error) {
        // Validate the raw query string to detect repeated or encoded parameter names
        $parts = explode('&', $_SERVER['QUERY_STRING'] ?? '');
        if (count($parts) !== 1) {
            return $error(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $error(400);
        }

        return new App\Response\JSON(json_encode(array_fill(0, 100, ['seed' => $seed])));
    })
    ->add('POST /deserialization', function () use ($error) {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $error(415);
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return $error(400);
        }
        try {
            $data = json_decode(file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $e) {
            return $error(400);
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return $error(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $error(400);
            }
            $checksum += (int) $item->id;
        }

        return new App\Response\JSON(json_encode(['count' => count($data->items), 'checksum' => $checksum]));
    })
    ->add('POST /upload', function () use ($singleFilePart, $error) {
        $content_type = $_SERVER['CONTENT_TYPE'] ?? '';
        if ('multipart/form-data' !== strtolower(trim(explode(';', $content_type, 2)[0]))) {
            return $error(415);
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
        // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space. bcharsnospace includes '='.
        if (null === $boundary || ! preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
            return $error(400);
        }
        // A query parameter named "file" cannot supply the file; unrelated parameters are allowed.
        $queryString = $_SERVER['QUERY_STRING'] ?? '';
        if ($queryString !== '') {
            foreach (explode('&', $queryString) as $param) {
                $pair = explode('=', $param, 2);
                if (urldecode($pair[0]) === 'file') {
                    return $error(400);
                }
            }
        }
        // PHP's multipart parser keeps only the last part of a repeated name and
        // accepts truncated bodies, so /upload reads the raw body instead.
        $file = $singleFilePart((string) file_get_contents('php://input'), $boundary);
        if (null === $file) {
            return $error(400);
        }
        $contents = $file['contents'];
        $size = strlen($contents);

        return new App\Response\JSON(json_encode([
            'first_byte' => 0 === $size ? null : ord($contents[0]),
            'last_byte' => 0 === $size ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]));
    });

$app->run();
