<?php

use Lemon\Kernel\Application;
use Lemon\Http\Request;
use Lemon\Http\Responses\EmptyResponse;
use Lemon\Protection\Middlwares\Csrf;
use Lemon\ResponseFactory;
use Lemon\Route;

require __DIR__.'/../vendor/autoload.php';

$app = Application::init(__DIR__);
// Keep Lemon's logger off without creating its default storage directory.
$app->add(\Lemon\Logging\Logger::class, new class extends \Psr\Log\NullLogger implements \Lemon\Contracts\Logging\Logger {});
// The contract validates raw JSON and query strings; global trimming would alter
// nested JSON values and turn malformed queries into server errors.
$app->get(\Lemon\Routing\Router::class)->routes()->exclude(\Lemon\Http\Middlewares\TrimStrings::class);

// The single selected file part named "file" of a multipart body, null when the
// body is malformed, a text field supplies "file", or more than one file part is
// selected. Parts with filename="" are unselected inputs and are ignored.
$singleFilePart = function (string $body, string $boundary): ?array {
    $delimiter = "\r\n--".$boundary;
    // The first delimiter opens the body, so it has no leading CRLF.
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
};

Route::get('/', function () {
    header('Date: ' . gmdate('D, d M Y H:i:s') . ' GMT');
    return '';
});

Route::get('/user/{id}', function (Request $request, $id) {
    header('Date: ' . gmdate('D, d M Y H:i:s') . ' GMT');
    $id = urldecode($id); // route parameters are not decoded
    if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
        return new EmptyResponse('', 400);
    }

    return ['id' => $id]; // arrays are sent as a JSON response
})->patern('a-zA-Z_\\-0-9%');

Route::post('/user', function () {
    header('Date: ' . gmdate('D, d M Y H:i:s') . ' GMT');
    return '';
})->exclude(Csrf::class); // Since Lemon by default checks csrf, we have to manualy disable it.

Route::get('/serialization', function (Request $request) {
    header('Date: ' . gmdate('D, d M Y H:i:s') . ' GMT');
    // Validate the raw query string to detect repeated or encoded parameter names
    $parts = explode('&', $request->query);
    if (1 !== count($parts)) {
        return new EmptyResponse('', 400);
    }
    $pair = explode('=', $parts[0], 2);
    $name = urldecode($pair[0]);
    $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
    if ('seed' !== $name || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
        return new EmptyResponse('', 400);
    }

    return array_fill(0, 100, ['seed' => $seed]);
});

Route::post('/deserialization', function (Request $request) {
    header('Date: ' . gmdate('D, d M Y H:i:s') . ' GMT');
    $type = strtolower(trim(explode(';', (string) $request->header('Content-Type'), 2)[0]));
    if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
        && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
        return new EmptyResponse('', 415);
    }
    if ('' !== $request->query) {
        return new EmptyResponse('', 400);
    }
    try {
        $data = json_decode($request->body, false, 512, JSON_THROW_ON_ERROR);
    } catch (JsonException $e) {
        return new EmptyResponse('', 400);
    }
    if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
        return new EmptyResponse('', 400);
    }
    $checksum = 0;
    foreach ($data->items as $item) {
        if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
            || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
            || floor($item->id) !== (float) $item->id) {
            return new EmptyResponse('', 400);
        }
        $checksum += (int) $item->id;
    }

    return ['count' => count($data->items), 'checksum' => $checksum];
})->exclude(Csrf::class);

Route::post('/upload', function (Request $request) use ($singleFilePart) {
    header('Date: ' . gmdate('D, d M Y H:i:s') . ' GMT');
    $contentType = (string) $request->header('Content-Type');
    if ('multipart/form-data' !== strtolower(trim(explode(';', $contentType, 2)[0]))) {
        return new EmptyResponse('', 415);
    }
    // RFC 2046 boundary: 1-70 bchars, no trailing space
    $boundary = null;
    foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
        $pair = explode('=', $parameter, 2);
        if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
            $boundary = trim($pair[1]);
            if (strlen($boundary) >= 2 && '"' === $boundary[0] && str_ends_with($boundary, '"')) {
                $boundary = substr($boundary, 1, -1);
            }
            break;
        }
    }
    if (null === $boundary || ! preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
        return new EmptyResponse('', 400);
    }
    // PHP's own multipart parser drops unselected parts and keeps only the last
    // part of a repeated name, so enable_post_data_reading is off (see
    // config.yaml) and the raw body is checked here instead.
    $file = $singleFilePart((string) $request->body, $boundary);
    if (null === $file) {
        return new EmptyResponse('', 400);
    }
    $contents = $file['contents'];
    $size = strlen($contents);

    return [
        'first_byte' => 0 === $size ? null : ord($contents[0]),
        'last_byte' => 0 === $size ? null : ord($contents[$size - 1]),
        'checksum' => hash('sha256', $contents),
    ];
})->exclude(Csrf::class);
