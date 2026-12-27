<?php

namespace App\Controllers;

use CodeIgniter\HTTP\Exceptions\HTTPException;

class Home extends BaseController
{
    public function index()
    {
        return '';
    }

    public function serialization()
    {
        // The URI query is collapsed by the framework, so validate the raw query string
        $query = (string)$this->request->getServer('QUERY_STRING');
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return $this->response->setStatusCode(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->response->setStatusCode(400);
        }

        return $this->response->setJSON(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserialization()
    {
        $type = strtolower(trim(explode(';', $this->request->getHeaderLine('Content-Type'), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->response->setStatusCode(415);
        }
        if ((string)$this->request->getServer('QUERY_STRING') !== '') {
            return $this->response->setStatusCode(400);
        }
        try {
            // Throws HTTPException when the body is not valid JSON
            $data = $this->request->getJSON();
        } catch (HTTPException $error) {
            return $this->response->setStatusCode(400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return $this->response->setStatusCode(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                return $this->response->setStatusCode(400);
            }
            $checksum += (int)$item->id;
        }

        return $this->response->setJSON(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function upload()
    {
        $type = strtolower(trim(explode(';', $this->request->getHeaderLine('Content-Type'), 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $this->response->setStatusCode(415);
        }
        if ((string)$this->request->getServer('QUERY_STRING') !== '') {
            return $this->response->setStatusCode(400);
        }
        // A text field cannot supply the file
        if ($this->request->getPost('file') !== null) {
            return $this->response->setStatusCode(400);
        }
        $file = $this->request->getFile('file');
        if ($file === null || $file->getError() !== UPLOAD_ERR_OK || $file->getName() === '') {
            return $this->response->setStatusCode(400);
        }
        $contents = file_get_contents($file->getTempName());
        if ($contents === false) {
            return $this->response->setStatusCode(400);
        }
        $size = strlen($contents);

        return $this->response->setJSON([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }
}
