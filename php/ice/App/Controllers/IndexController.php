<?php

namespace App\Controllers;

class IndexController extends \Ice\Mvc\Controller
{
    public function indexAction()
    {
    }

    public function getUserAction($id)
    {
        // The _url parameter is urldecoded by PHP before routing
        if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->error(400);
        }
        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setContent(json_encode(['id' => $id]));

        return $this->response;
    }

    public function postUserAction()
    {
    }

    public function getSerializationAction()
    {
        // Validate the raw query string to detect repeated or encoded parameter names
        $parts = $this->queryParts();
        if (1 !== count($parts)) {
            return $this->error(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ('seed' !== $name || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->error(400);
        }
        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setContent(json_encode(array_fill(0, 100, ['seed' => $seed])));

        return $this->response;
    }

    public function postDeserializationAction()
    {
        $type = strtolower(trim(explode(';', (string) $this->request->getServer('CONTENT_TYPE'), 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->error(415);
        }
        if (0 !== count($this->queryParts())) {
            return $this->error(400);
        }
        try {
            $data = json_decode(file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $e) {
            return $this->error(400);
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return $this->error(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $this->error(400);
            }
            $checksum += (int) $item->id;
        }
        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setContent(json_encode(['count' => count($data->items), 'checksum' => $checksum]));

        return $this->response;
    }

    public function postUploadAction()
    {
        $contentType = (string) $this->request->getServer('CONTENT_TYPE');
        if ('multipart/form-data' !== strtolower(trim(explode(';', $contentType, 2)[0]))) {
            return $this->error(415);
        }
        if (0 !== count($this->queryParts())) {
            return $this->error(400);
        }
        // RFC 2046 boundary: 1-70 characters from a restricted set
        $boundary = null;
        foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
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
            return $this->error(400);
        }
        $file = $this->request->getFiles('file');
        if (! is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK
            || ($file['name'] ?? '') === '' || ! is_uploaded_file($file['tmp_name'] ?? '')) {
            return $this->error(400);
        }
        if (null !== $this->request->getPost('file')) { // a text field cannot supply the file
            return $this->error(400);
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
        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setContent(json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]));

        return $this->response;
    }

    /**
     * Raw query string parts without the _url parameter prepended by the nginx rewrite
     */
    private function queryParts(): array
    {
        return array_values(array_filter(explode('&', $_SERVER['QUERY_STRING'] ?? ''), function ($part) {
            return '' !== $part && '_url' !== urldecode(explode('=', $part, 2)[0]);
        }));
    }

    private function error(int $code)
    {
        $this->response->setStatus($code);

        return $this->response;
    }
}
