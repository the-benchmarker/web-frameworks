<?php

namespace app\controller;

use support\Request;
use support\Response;
use Webman\Http\UploadFile;

class User
{
    public function index(Request $request)
    {
        return $this->respond();
    }

    public function view(Request $request, $id)
    {
        $id = rawurldecode((string)$id);
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->respond(400);
        }

        return $this->json(['id' => $id]);
    }

    public function create(Request $request)
    {
        return $this->respond();
    }

    public function serialization(Request $request)
    {
        // Validate the raw query string to detect repeated or
        // percent-encoded parameter names before they are collapsed.
        $parts = explode('&', $request->queryString());
        if (count($parts) !== 1) {
            return $this->respond(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->respond(400);
        }

        return $this->json(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserialization(Request $request)
    {
        $contentType = (string)$request->header('content-type', '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->respond(415);
        }
        if ($request->queryString() !== '') {
            return $this->respond(400);
        }
        try {
            $data = json_decode($request->rawBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return $this->respond(400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return $this->respond(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                return $this->respond(400);
            }
            $checksum += (int)$item->id;
        }

        return $this->json(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function upload(Request $request)
    {
        $contentType = (string)$request->header('content-type', '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $this->respond(415);
        }
        if (!$this->validBoundary($contentType)) {
            return $this->respond(400);
        }
        if ($request->queryString() !== '') {
            return $this->respond(400);
        }
        $file = $request->file('file');
        $post = (array)$request->post();
        if (!$file instanceof UploadFile || !$file->isValid() || $file->getUploadName() === ''
            || array_key_exists('file', $post)) {
            return $this->respond(400);
        }
        $path = $file->getPathname();
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        $stream = fopen($path, 'rb');
        while (!feof($stream)) {
            $chunk = fread($stream, 65536);
            if ($chunk === false || $chunk === '') {
                break;
            }
            $first ??= ord($chunk[0]);
            $last = ord($chunk[strlen($chunk) - 1]);
            hash_update($hash, $chunk);
        }
        fclose($stream);
        // Clean up the temporary upload file.
        @unlink($path);

        return $this->json(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }

    /**
     * Creates a response with the Date header required by the benchmark contract
     * (Workerman, which webman runs on, does not add one itself).
     */
    private function respond(int $status = 200, array $headers = [], string $body = ''): Response
    {
        $headers['Date'] = gmdate('D, d M Y H:i:s') . ' GMT';

        return new Response($status, $headers, $body);
    }

    private function json(array $data): Response
    {
        return $this->respond(200, ['Content-Type' => 'application/json'], json_encode($data, JSON_THROW_ON_ERROR));
    }

    /**
     * Validates the boundary parameter of a multipart Content-Type header.
     */
    private function validBoundary(string $contentType): bool
    {
        if (preg_match('/;\s*boundary\s*=\s*"([^"]*)"/i', $contentType, $matches)) {
            $boundary = $matches[1];
        } elseif (preg_match('/;\s*boundary\s*=\s*([^;\s]*)/i', $contentType, $matches)) {
            $boundary = $matches[1];
        } else {
            return false;
        }

        return $boundary !== '' && strlen($boundary) <= 70
            && preg_match('/\A[0-9A-Za-z\'()+_,\/.=:? -]+\z/D', $boundary) === 1
            && !str_ends_with($boundary, ' ');
    }
}
