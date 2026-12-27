<?php

// -----------------------------------------------
// Load Dependencies (additional PHP files)
// -----------------------------------------------

// Setup a PHP Autoloader
// This allows classes to be dynamically loaded and is included when
// dependencies are installed through the PHP Package Manager Composer.
//
// require __DIR__ . '/../vendor/autoload.php';

// Or for a minimal site when using FastSitePHP only the following 2 files
// need to be included.
//
// Using location based on install from:
//     composer require fastsitephp/fastsitephp
//
// This also assumes that this file is located under a [public]
// directory (or directory with another name and same dir structure)
//
require __DIR__ . '/../vendor/fastsitephp/fastsitephp/src/Application.php';
require __DIR__ . '/../vendor/fastsitephp/fastsitephp/src/Route.php';
require __DIR__ . '/../vendor/fastsitephp/fastsitephp/src/Web/Response.php';

// -----------------------------------------------
// Create the setup the Application Object with
// Error Handling and UTC for the Timezone
// -----------------------------------------------

$app = new \FastSitePHP\Application();
$app->setup('UTC');

// -----------------------------------------------
// Define Routes
// -----------------------------------------------

// Error response with a status code not supported by [Application->statusCode()]
$error = function (int $code) use ($app) {
    $response = new \FastSitePHP\Web\Response($app);
    $response->statusCode($code);
    $response->content('');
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

$app->get('/', function () {
    return '';
});

$app->post('/user', function () {
    return '';
});

$app->get('/user/:id', function ($id) use ($error) {
    // Route parameters are urldecoded by the router
    if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
        return $error(400);
    }
    // Arrays returned from a route are sent as a JSON response
    return ['id' => $id];
});

$app->get('/serialization', function () use ($error) {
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
    return array_fill(0, 100, ['seed' => $seed]);
});

$app->post('/deserialization', function () use ($error) {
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
    return ['count' => count($data->items), 'checksum' => $checksum];
});

$app->post('/upload', function () use ($error, $singleFilePart) {
    $content_type = $_SERVER['CONTENT_TYPE'] ?? '';
    if ('multipart/form-data' !== strtolower(trim(explode(';', $content_type, 2)[0]))) {
        return $error(415);
    }
    if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
        return $error(400);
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
    if (null === $boundary || ! preg_match("/\A[0-9A-Za-z'()+_,.\/:?-](?:[0-9A-Za-z'()+_,.\/:? -]{0,68}[0-9A-Za-z'()+_,.\/:?-])?\z/", $boundary)) {
        return $error(400);
    }
    // PHP's multipart parser keeps only the last part of a repeated name and
    // accepts truncated bodies, so /upload reads the raw body instead.
    $file = $singleFilePart((string) file_get_contents('php://input'), $boundary);
    if (null === $file) {
        return $error(400);
    }
    $contents = $file['contents'];
    $size = strlen($contents);
    return [
        'first_byte' => 0 === $size ? null : ord($contents[0]),
        'last_byte' => 0 === $size ? null : ord($contents[$size - 1]),
        'checksum' => hash('sha256', $contents),
    ];
});

// -------------------------
// Run the application
// -------------------------

$app->run();
