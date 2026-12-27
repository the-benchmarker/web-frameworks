<?php

use Psr\Http\Message\ResponseInterface as Response;
use Psr\Http\Message\ServerRequestInterface as Request;
use Psr\Http\Message\UploadedFileInterface;
use Slim\Factory\AppFactory;
use Slim\Psr7\Factory\ServerRequestFactory;
use Slim\Psr7\Factory\StreamFactory;
use Slim\Psr7\UploadedFile;

require __DIR__ . '/vendor/autoload.php';

global $app;

$app = AppFactory::create();

$json = static function (Response $response, mixed $value): Response {
    $response->getBody()->write(json_encode($value, JSON_THROW_ON_ERROR));
    return $response->withHeader('Content-Type', 'application/json');
};

$app->get('/', static fn (Request $request, Response $response): Response => $response);
$app->post('/user', static fn (Request $request, Response $response): Response => $response);

$app->get('/user/{id}', static function (Request $request, Response $response, array $args) use ($json): Response {
    $id = $args['id'];
    if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
        return $response->withStatus(400);
    }

    return $json($response, ['id' => $id]);
});

$app->get('/serialization', static function (Request $request, Response $response) use ($json): Response {
    $query = $request->getUri()->getQuery();
    $parts = explode('&', $query);
    if (count($parts) !== 1) {
        return $response->withStatus(400);
    }
    $pair = explode('=', $parts[0], 2);
    $name = urldecode($pair[0]);
    $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
    if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
        return $response->withStatus(400);
    }

    return $json($response, array_fill(0, 100, ['seed' => $seed]));
});

$app->post('/deserialization', static function (Request $request, Response $response) use ($json): Response {
    $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
    if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
        && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
        return $response->withStatus(415);
    }
    if ($request->getUri()->getQuery() !== '') {
        return $response->withStatus(400);
    }
    try {
        $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
    } catch (JsonException $error) {
        return $response->withStatus(400);
    }
    if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
        return $response->withStatus(400);
    }
    $checksum = 0;
    foreach ($data->items as $item) {
        if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
            || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
            || floor($item->id) !== (float) $item->id) {
            return $response->withStatus(400);
        }
        $checksum += (int) $item->id;
    }

    return $json($response, ['count' => count($data->items), 'checksum' => $checksum]);
});

$app->post('/upload', static function (Request $request, Response $response) use ($json): Response {
    $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
    if ($type !== 'multipart/form-data') {
        return $response->withStatus(415);
    }
    if ($request->getUri()->getQuery() !== '') {
        return $response->withStatus(400);
    }
    $file = $request->getUploadedFiles()['file'] ?? null;
    if (!$file instanceof UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
        || $file->getClientFilename() === '') {
        return $response->withStatus(400);
    }
    $stream = $file->getStream();
    $hash = hash_init('sha256');
    $first = null;
    $last = null;
    while (!$stream->eof()) {
        $chunk = $stream->read(65536);
        if ($chunk !== '') {
            $first ??= ord($chunk[0]);
            $last = ord($chunk[strlen($chunk) - 1]);
            hash_update($hash, $chunk);
        }
    }

    return $json($response, ['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
});

//$app->run();
function run(): string
{
    global $app;

    ob_start();

    // Adapterman decodes the request into the superglobals and php://input is
    // not readable under Workerman, so build the PSR-7 request from the
    // decoded globals: the raw body is in $GLOBALS['HTTP_RAW_REQUEST_DATA']
    // and uploaded files in $_FILES.
    $request = (new ServerRequestFactory())->createServerRequest(
        $_SERVER['REQUEST_METHOD'] ?? 'GET',
        $_SERVER['REQUEST_URI'] ?? '/',
        $_SERVER
    );
    $request = $request
        ->withBody((new StreamFactory())->createStream($GLOBALS['HTTP_RAW_REQUEST_DATA'] ?? ''))
        ->withUploadedFiles(UploadedFile::createFromGlobals($_SERVER));

    $app->run($request);

    return ob_get_clean();
}
