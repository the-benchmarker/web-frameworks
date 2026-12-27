<?php

namespace App\Controllers;

use Hleb\Base\Controller;
use Hleb\HttpMethods\External\Response as SystemResponse;
use Hleb\Static\Request;

class BenchmarkController extends Controller
{
    public function index(): SystemResponse
    {
        return new SystemResponse('');
    }

    public function user(string $id): SystemResponse
    {
        $id = rawurldecode($id);
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return new SystemResponse('', 400);
        }

        return $this->json(['id' => $id]);
    }

    public function create(): SystemResponse
    {
        return new SystemResponse('');
    }

    public function serialization(): SystemResponse
    {
        // The framework keeps a leading '?' in the query string of the request URI.
        $query = Request::getUri()->getQuery();
        if ($query !== '' && $query[0] === '?') {
            $query = substr($query, 1);
        }
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return new SystemResponse('', 400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return new SystemResponse('', 400);
        }

        return $this->json(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserialization(): SystemResponse
    {
        $type = strtolower(trim(explode(';', Request::getHeaderLine('Content-Type'), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return new SystemResponse('', 415);
        }
        if (Request::getUri()->getQuery() !== '') {
            return new SystemResponse('', 400);
        }
        try {
            $data = json_decode(Request::getRawBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return new SystemResponse('', 400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return new SystemResponse('', 400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return new SystemResponse('', 400);
            }
            $checksum += (int) $item->id;
        }

        return $this->json(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function upload(): SystemResponse
    {
        $contentType = Request::getHeaderLine('Content-Type');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            return new SystemResponse('', 415);
        }
        if (preg_match('/;\s*boundary\s*=\s*"([^"]*)"/i', $contentType, $matches)) {
            $boundary = $matches[1];
        } elseif (preg_match('/;\s*boundary\s*=\s*([^;\s]*)/i', $contentType, $matches)) {
            $boundary = $matches[1];
        } else {
            $boundary = null;
        }
        if ($boundary === null || $boundary === '' || strlen($boundary) > 70
            || !preg_match('/\A[0-9A-Za-z\'()+_,\/.=:? -]+\z/D', $boundary) || str_ends_with($boundary, ' ')) {
            return new SystemResponse('', 400);
        }
        if (Request::getUri()->getQuery() !== '') {
            return new SystemResponse('', 400);
        }

        $file = Request::getFiles('file');
        $tmpPath = null;
        if (is_array($file) && isset($file['tmp_name']) && is_string($file['tmp_name']) && $file['tmp_name'] !== '') {
            $tmpPath = $file['tmp_name'];
        }

        $valid = false;
        $first = null;
        $last = null;
        $checksum = null;
        if (is_object($file) && method_exists($file, 'getStream')) {
            // PSR-7 uploaded file, as provided by the RoadRunner engine.
            $valid = $file->getError() === UPLOAD_ERR_OK && $file->getClientFilename() !== '';
            if ($valid) {
                [$first, $last, $checksum] = $this->hashStream($file->getStream());
            }
        } elseif (is_array($file) && $tmpPath !== null) {
            // Classic $_FILES structure, as provided by the PHP-FPM, Swoole and Workerman engines.
            $valid = ($file['error'] ?? UPLOAD_ERR_NO_FILE) === UPLOAD_ERR_OK && ($file['name'] ?? '') !== '';
            if ($valid) {
                [$first, $last, $checksum] = $this->hashFile($tmpPath);
            }
        }
        if ($tmpPath !== null) {
            // Clean up the temporary upload file.
            @unlink($tmpPath);
        }
        if (!$valid || array_key_exists('file', Request::allPost())) {
            return new SystemResponse('', 400);
        }

        return $this->json(['first_byte' => $first, 'last_byte' => $last, 'checksum' => $checksum]);
    }

    private function json(array $data): SystemResponse
    {
        return new SystemResponse(json_encode($data, JSON_THROW_ON_ERROR), 200, ['Content-Type' => 'application/json']);
    }

    private function hashFile(string $path): array
    {
        $stream = fopen($path, 'rb');
        $result = $this->hashStream($stream);
        fclose($stream);

        return $result;
    }

    private function hashStream($stream): array
    {
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        if (is_resource($stream)) {
            while (!feof($stream)) {
                $chunk = fread($stream, 65536);
                if ($chunk === false || $chunk === '') {
                    break;
                }
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        } else {
            while (!$stream->eof()) {
                $chunk = $stream->read(65536);
                if ($chunk !== '') {
                    $first ??= ord($chunk[0]);
                    $last = ord($chunk[strlen($chunk) - 1]);
                    hash_update($hash, $chunk);
                }
            }
        }

        return [$first, $last, hash_final($hash)];
    }
}
