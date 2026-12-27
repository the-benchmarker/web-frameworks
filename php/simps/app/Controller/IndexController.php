<?php

declare(strict_types=1);
/**
 * This file is part of Simps.
 *
 * @link     https://simps.io
 * @document https://doc.simps.io
 * @license  https://github.com/simple-swoole/simps/blob/master/LICENSE
 */

namespace App\Controller;

class IndexController
{
    public function index($request, $response)
    {
        $response->end('');
    }

    public function get($request, $response, $data)
    {
        // The router matches the raw (still percent-encoded) request path.
        $id = urldecode((string) ($data['id'] ?? ''));
        if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
            $response->status(400);
            $response->end('');

            return;
        }

        $response->header('Content-Type', 'application/json');
        $response->end(json_encode(['id' => $id]));
    }

    public function create($request, $response)
    {
        $response->end('');
    }

    public function serialization($request, $response)
    {
        $query = $request->server['query_string'] ?? '';
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            $response->status(400);
            $response->end('');

            return;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            $response->status(400);
            $response->end('');

            return;
        }

        $response->header('Content-Type', 'application/json');
        $response->end(json_encode(array_fill(0, 100, ['seed' => $seed])));
    }

    public function deserialization($request, $response)
    {
        $type = strtolower(trim(explode(';', $request->header['content-type'] ?? '', 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            $response->status(415);
            $response->end('');

            return;
        }
        if (($request->server['query_string'] ?? '') !== '') {
            $response->status(400);
            $response->end('');

            return;
        }
        try {
            $data = json_decode($request->rawContent(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            $response->status(400);
            $response->end('');

            return;
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            $response->status(400);
            $response->end('');

            return;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                $response->status(400);
                $response->end('');

                return;
            }
            $checksum += (int) $item->id;
        }

        $response->header('Content-Type', 'application/json');
        $response->end(json_encode(['count' => count($data->items), 'checksum' => $checksum]));
    }

    public function upload($request, $response)
    {
        $contentType = $request->header['content-type'] ?? '';
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            $response->status(415);
            $response->end('');

            return;
        }
        if (($request->server['query_string'] ?? '') !== '') {
            $response->status(400);
            $response->end('');

            return;
        }
        if (! $this->isValidBoundary($contentType)) {
            $response->status(400);
            $response->end('');

            return;
        }
        $file = $request->files['file'] ?? null;
        // A text field named "file" must not stand in for the uploaded file.
        if (! is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK
            || ($file['name'] ?? '') === '' || isset($request->post['file'])) {
            $response->status(400);
            $response->end('');

            return;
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

        $response->header('Content-Type', 'application/json');
        $response->end(json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]));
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
