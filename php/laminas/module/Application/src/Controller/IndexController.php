<?php

declare(strict_types=1);

namespace Application\Controller;

use JsonException;
use Laminas\Mvc\Controller\AbstractActionController;

class IndexController extends AbstractActionController
{
    public function indexAction()
    {
        return $this->getResponse()->setContent('');
    }

    public function userIdAction()
    {
        // Segment route parameters are rawurldecoded before they reach the action
        $id = $this->params()->fromRoute('id');
        if (!is_string($id) || !preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->getResponse()->setStatusCode(400);
        }

        return $this->jsonResponse(['id' => $id]);
    }

    public function userAction()
    {
        // Route matching ignores the HTTP method, so dispatch on it here
        if ($this->getRequest()->isPost()) {
            return $this->getResponse()->setContent('');
        }

        return $this->getResponse()->setStatusCode(400);
    }

    public function serializationAction()
    {
        // The query parameters are collapsed by the framework, so validate the raw query string
        $query = (string)$this->getRequest()->getServer('QUERY_STRING', '');
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return $this->getResponse()->setStatusCode(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->getResponse()->setStatusCode(400);
        }

        return $this->jsonResponse(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserializationAction()
    {
        $type = strtolower(trim(explode(';', $this->contentType(), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->getResponse()->setStatusCode(415);
        }
        if ((string)$this->getRequest()->getServer('QUERY_STRING', '') !== '') {
            return $this->getResponse()->setStatusCode(400);
        }
        try {
            $data = json_decode($this->getRequest()->getContent(), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $error) {
            return $this->getResponse()->setStatusCode(400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return $this->getResponse()->setStatusCode(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                return $this->getResponse()->setStatusCode(400);
            }
            $checksum += (int)$item->id;
        }

        return $this->jsonResponse(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function uploadAction()
    {
        $type = strtolower(trim(explode(';', $this->contentType(), 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $this->getResponse()->setStatusCode(415);
        }
        if ((string)$this->getRequest()->getServer('QUERY_STRING', '') !== '') {
            return $this->getResponse()->setStatusCode(400);
        }
        // A text field cannot supply the file
        if ($this->getRequest()->getPost('file') !== null) {
            return $this->getResponse()->setStatusCode(400);
        }
        $file = $this->getRequest()->getFiles('file');
        if (!is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK || ($file['name'] ?? '') === '') {
            return $this->getResponse()->setStatusCode(400);
        }
        $contents = file_get_contents($file['tmp_name']);
        if ($contents === false) {
            return $this->getResponse()->setStatusCode(400);
        }
        $size = strlen($contents);

        return $this->jsonResponse([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }

    private function contentType(): string
    {
        $header = $this->getRequest()->getHeader('Content-Type');

        return $header ? $header->getFieldValue() : '';
    }

    private function jsonResponse(array $data)
    {
        $response = $this->getResponse();
        $response->getHeaders()->addHeaderLine('Content-Type', 'application/json');

        return $response->setContent(json_encode($data));
    }
}
