<?php

declare(strict_types=1);
/**
 * This file is part of Hyperf.
 *
 * @link     https://www.hyperf.io
 * @document https://doc.hyperf.io
 * @contact  group@hyperf.io
 * @license  https://github.com/hyperf/hyperf/blob/master/LICENSE
 */

namespace App\Controller;

use Hyperf\HttpServer\Contract\RequestInterface;
use Hyperf\HttpServer\Contract\ResponseInterface;
use Psr\Http\Message\UploadedFileInterface;

class IndexController
{
    public function index()
    {
        return '';
    }

    public function get(string $id, ResponseInterface $response)
    {
        // The router matches the raw (still percent-encoded) request path.
        $id = urldecode($id);
        if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $response->raw('')->withStatus(400);
        }

        return $response->json(['id' => $id]);
    }

    public function create()
    {
        return '';
    }

    public function serialization(RequestInterface $request, ResponseInterface $response)
    {
        $query = $request->getUri()->getQuery();
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return $response->raw('')->withStatus(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $response->raw('')->withStatus(400);
        }

        return $response->json(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserialization(RequestInterface $request, ResponseInterface $response)
    {
        $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $response->raw('')->withStatus(415);
        }
        if ($request->getUri()->getQuery() !== '') {
            return $response->raw('')->withStatus(400);
        }
        try {
            $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return $response->raw('')->withStatus(400);
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return $response->raw('')->withStatus(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $response->raw('')->withStatus(400);
            }
            $checksum += (int) $item->id;
        }

        return $response->json(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function upload(RequestInterface $request, ResponseInterface $response)
    {
        $contentType = $request->getHeaderLine('Content-Type');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $response->raw('')->withStatus(415);
        }
        if ($request->getUri()->getQuery() !== '') {
            return $response->raw('')->withStatus(400);
        }
        if (! $this->isValidBoundary($contentType)) {
            return $response->raw('')->withStatus(400);
        }
        $file = $request->getUploadedFiles()['file'] ?? null;
        // A text field named "file" must not stand in for the uploaded file.
        if (! $file instanceof UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
            || $file->getClientFilename() === '' || $request->post('file') !== null) {
            return $response->raw('')->withStatus(400);
        }
        $stream = $file->getStream();
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        while (! $stream->eof()) {
            $chunk = $stream->read(65536);
            if ($chunk !== '') {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }

        return $response->json(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }

    /**
     * Validate the multipart boundary parameter against RFC 2046 bchars.
     */
    private function isValidBoundary(string $contentType): bool
    {
        if (! preg_match('/;\s*boundary\s*=\s*(?:"([^"]*)"|([^;]*))/i', $contentType, $matches)) {
            return false;
        }
        $boundary = $matches[1] !== '' ? $matches[1] : trim($matches[2] ?? '');
        if ($boundary === '' || str_ends_with($boundary, ' ')) {
            return false;
        }

        return (bool) preg_match('/\A[0-9A-Za-z\'()+_,.\/:=? -]+\z/D', $boundary);
    }
}
