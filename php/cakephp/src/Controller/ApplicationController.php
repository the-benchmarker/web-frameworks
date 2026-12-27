<?php

namespace App\Controller;

use Cake\Controller\Controller;
use Cake\Http\Response;
use JsonException;
use Psr\Http\Message\UploadedFileInterface;

class ApplicationController extends Controller
{
    public function index(): Response
    {
        return $this->response;
    }

    public function serialization(): Response
    {
        $query = $this->request->getUri()->getQuery();
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return $this->response->withStatus(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->response->withStatus(400);
        }

        return $this->jsonResponse(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserialization(): Response
    {
        $type = strtolower(trim(explode(';', $this->request->getHeaderLine('Content-Type'), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->response->withStatus(415);
        }
        if ($this->request->getUri()->getQuery() !== '') {
            return $this->response->withStatus(400);
        }
        try {
            $data = json_decode((string)$this->request->getBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $error) {
            return $this->response->withStatus(400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return $this->response->withStatus(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                return $this->response->withStatus(400);
            }
            $checksum += (int)$item->id;
        }

        return $this->jsonResponse(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function upload(): Response
    {
        $type = strtolower(trim(explode(';', $this->request->getHeaderLine('Content-Type'), 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $this->response->withStatus(415);
        }
        if ($this->request->getUri()->getQuery() !== '') {
            return $this->response->withStatus(400);
        }
        $parsed = $this->request->getParsedBody();
        if (is_array($parsed) && array_key_exists('file', $parsed)) {
            return $this->response->withStatus(400);
        }
        $file = $this->request->getUploadedFiles()['file'] ?? null;
        if (!$file instanceof UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
            || $file->getClientFilename() === '') {
            return $this->response->withStatus(400);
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

        return $this->jsonResponse(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }

    private function jsonResponse(array $data): Response
    {
        return $this->response
            ->withType('application/json')
            ->withStringBody(json_encode($data));
    }
}
