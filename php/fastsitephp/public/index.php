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

$app->post('/upload', function () use ($error) {
    $content_type = $_SERVER['CONTENT_TYPE'] ?? '';
    if ('multipart/form-data' !== strtolower(trim(explode(';', $content_type, 2)[0]))) {
        return $error(415);
    }
    if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
        return $error(400);
    }
    // RFC 2046 boundary: 1-70 characters from a restricted set
    $boundary = null;
    foreach (array_slice(explode(';', $content_type), 1) as $parameter) {
        $pair = explode('=', $parameter, 2);
        if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
            $boundary = trim($pair[1]);
            if (str_starts_with($boundary, '"')) {
                $boundary = substr($boundary, 1, -1);
            }
            break;
        }
    }
    if (null === $boundary || ! preg_match('/\A[A-Za-z0-9\'()+_,.\/:=? -]{1,70}\z/D', $boundary)) {
        return $error(400);
    }
    // Multipart forms are read from the superglobal variables $_POST and $_FILES
    $file = $_FILES['file'] ?? null;
    if (! is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK
        || ($file['name'] ?? '') === '' || ! is_uploaded_file($file['tmp_name'] ?? '')) {
        return $error(400);
    }
    if (isset($_POST['file'])) { // a text field cannot supply the file
        return $error(400);
    }
    $stream = fopen($file['tmp_name'], 'rb');
    $hash = hash_init('sha256');
    $first = null;
    $last = null;
    while (! feof($stream)) {
        $chunk = fread($stream, 65536);
        if ($chunk !== false && $chunk !== '') {
            $first ??= ord($chunk[0]);
            $last = ord($chunk[strlen($chunk) - 1]);
            hash_update($hash, $chunk);
        }
    }
    fclose($stream);
    return ['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)];
});

// -------------------------
// Run the application
// -------------------------

$app->run();
