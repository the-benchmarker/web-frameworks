<?php

namespace App\Controllers;

use One\Http\Controller;

class IndexController extends Controller
{
    public function index()
    {
        return '';
    }

    public function get($id = '')
    {
        // The router splits path segments that contain dots, so make sure the
        // route parameter covers the whole path segment.
        if ($this->request->uri() !== '/user/' . $id) {
            $this->response->code(400);
            return '';
        }
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            $this->response->code(400);
            return '';
        }

        $this->response->header('Content-Type', 'application/json');
        return json_encode(['id' => $id]);
    }

    public function create()
    {
        return '';
    }

    public function serialization()
    {
        $query = $this->request->server('QUERY_STRING', '');
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            $this->response->code(400);
            return '';
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            $this->response->code(400);
            return '';
        }

        $this->response->header('Content-Type', 'application/json');
        return json_encode(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserialization()
    {
        $type = strtolower(trim(explode(';', $this->request->server('CONTENT_TYPE', ''), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            $this->response->code(415);
            return '';
        }
        if ($this->request->server('QUERY_STRING', '') !== '') {
            $this->response->code(400);
            return '';
        }
        try {
            $data = json_decode($this->request->input(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            $this->response->code(400);
            return '';
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            $this->response->code(400);
            return '';
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                $this->response->code(400);
                return '';
            }
            $checksum += (int) $item->id;
        }

        $this->response->header('Content-Type', 'application/json');
        return json_encode(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function upload()
    {
        $contentType = $this->request->server('CONTENT_TYPE', '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            $this->response->code(415);
            return '';
        }
        if ($this->request->server('QUERY_STRING', '') !== '') {
            $this->response->code(400);
            return '';
        }
        if (!$this->isValidBoundary($contentType)) {
            $this->response->code(400);
            return '';
        }
        $files = $this->request->file();
        $file = $files['file'] ?? null;
        // A text field named "file" must not stand in for the uploaded file.
        if (!is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK
            || ($file['name'] ?? '') === '' || $this->request->post('file') !== null) {
            $this->response->code(400);
            return '';
        }
        $stream = fopen($file['tmp_name'], 'rb');
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        while (!feof($stream)) {
            $chunk = fread($stream, 65536);
            if ($chunk !== false && $chunk !== '') {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }
        fclose($stream);

        $this->response->header('Content-Type', 'application/json');
        return json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }

    /**
     * Validate the multipart boundary parameter against RFC 2046 bchars.
     */
    private function isValidBoundary(string $contentType): bool
    {
        if (!preg_match('/;\s*boundary\s*=\s*(?:"([^"]*)"|([^;]*))/i', $contentType, $matches)) {
            return false;
        }
        $boundary = $matches[1] !== '' ? $matches[1] : trim($matches[2] ?? '');
        if ($boundary === '' || str_ends_with($boundary, ' ')) {
            return false;
        }

        return (bool) preg_match('/\A[0-9A-Za-z\'()+_,.\/:=? -]+\z/D', $boundary);
    }
}
