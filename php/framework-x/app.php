<?php

require_once __DIR__ . '/vendor/autoload.php';

use FrameworkX\App;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Message\UploadedFileInterface;
use React\Http\Message\Response;

$json = static function (array $data): Response {
    return Response::json($data);
};

$app = new App();

$app->get('/', fn (ServerRequestInterface $request) => Response::plaintext(''));
$app->post('/user', fn (ServerRequestInterface $request) => Response::plaintext(''));

$app->get('/user/{id}', static function (ServerRequestInterface $request) use ($json): Response {
    $id = $request->getAttribute('id');
    if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
        return Response::plaintext('')->withStatus(400);
    }

    return $json(['id' => $id]);
});

$app->get('/serialization', static function (ServerRequestInterface $request) use ($json): Response {
    $query = $request->getUri()->getQuery();
    $parts = explode('&', $query);
    if (count($parts) !== 1) {
        return Response::plaintext('')->withStatus(400);
    }
    $pair = explode('=', $parts[0], 2);
    $name = urldecode($pair[0]);
    $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
    if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
        return Response::plaintext('')->withStatus(400);
    }

    return $json(array_fill(0, 100, ['seed' => $seed]));
});

$app->post('/deserialization', static function (ServerRequestInterface $request) use ($json): Response {
    $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
    if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
        && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
        return Response::plaintext('')->withStatus(415);
    }
    if ($request->getUri()->getQuery() !== '') {
        return Response::plaintext('')->withStatus(400);
    }
    try {
        $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
    } catch (JsonException $error) {
        return Response::plaintext('')->withStatus(400);
    }
    if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
        return Response::plaintext('')->withStatus(400);
    }
    $checksum = 0;
    foreach ($data->items as $item) {
        if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
            || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
            || floor($item->id) !== (float) $item->id) {
            return Response::plaintext('')->withStatus(400);
        }
        $checksum += (int) $item->id;
    }

    return $json(['count' => count($data->items), 'checksum' => $checksum]);
});

$app->post('/upload', static function (ServerRequestInterface $request) use ($json): Response {
    $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
    if ($type !== 'multipart/form-data') {
        return Response::plaintext('')->withStatus(415);
    }
    if ($request->getUri()->getQuery() !== '') {
        return Response::plaintext('')->withStatus(400);
    }
    $file = $request->getUploadedFiles()['file'] ?? null;
    if (!$file instanceof UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
        || $file->getClientFilename() === '') {
        return Response::plaintext('')->withStatus(400);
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

    return $json(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
});

$app->run();
