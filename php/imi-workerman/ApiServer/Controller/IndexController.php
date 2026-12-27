<?php

namespace ImiApp\ApiServer\Controller;

use Imi\Server\Http\Route\Annotation\Route;
use Imi\Server\Http\Route\Annotation\Action;
use Imi\Server\Http\Controller\HttpController;
use Imi\Server\Http\Route\Annotation\Controller;
use Imi\Server\Http\Message\Contract\IHttpResponse;
use Psr\Http\Message\UploadedFileInterface;

/**
 * @Controller
 */
class IndexController extends HttpController
{
    /**
     * @Action
     * @Route(url="/", method="GET")
     * @return mixed
     */
    public function index(): IHttpResponse
    {
        // Workerman does not send a Date header, so add one explicitly.
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/user/{id}", method="GET")
     * @return mixed
     */
    public function get($id): IHttpResponse
    {
        // The router matches the raw (still percent-encoded) request path.
        $id = urldecode((string) $id);
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            $this->response->setStatus(400);
            return $this->response;
        }

        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        $this->response->getBody()->write(json_encode(['id' => $id]));
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/user", method="POST")
     */
    public function create(): IHttpResponse
    {
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/serialization", method="GET")
     * @return mixed
     */
    public function serialization(): IHttpResponse
    {
        // IMI rebuilds the URI query from parsed parameters, so read the raw
        // query string from the underlying Workerman request instead.
        $query = $this->request->getWorkermanRequest()->queryString();
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            $this->response->setStatus(400);
            return $this->response;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            $this->response->setStatus(400);
            return $this->response;
        }

        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        $this->response->getBody()->write(json_encode(array_fill(0, 100, ['seed' => $seed])));
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/deserialization", method="POST")
     * @return mixed
     */
    public function deserialization(): IHttpResponse
    {
        $type = strtolower(trim(explode(';', $this->request->getHeaderLine('Content-Type'), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            $this->response->setStatus(415);
            return $this->response;
        }
        if ($this->request->getWorkermanRequest()->queryString() !== '') {
            $this->response->setStatus(400);
            return $this->response;
        }
        try {
            $data = json_decode($this->request->getBody()->getContents(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            $this->response->setStatus(400);
            return $this->response;
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            $this->response->setStatus(400);
            return $this->response;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                $this->response->setStatus(400);
                return $this->response;
            }
            $checksum += (int) $item->id;
        }

        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        $this->response->getBody()->write(json_encode(['count' => count($data->items), 'checksum' => $checksum]));
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/upload", method="POST")
     * @return mixed
     */
    public function upload(): IHttpResponse
    {
        $contentType = $this->request->getHeaderLine('Content-Type');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            $this->response->setStatus(415);
            return $this->response;
        }
        if ($this->request->getWorkermanRequest()->queryString() !== '') {
            $this->response->setStatus(400);
            return $this->response;
        }
        if (!$this->isValidBoundary($contentType)) {
            $this->response->setStatus(400);
            return $this->response;
        }
        $file = $this->request->getUploadedFiles()['file'] ?? null;
        // A text field named "file" must not stand in for the uploaded file.
        if (!$file instanceof UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
            || $file->getClientFilename() === '' || $this->request->post('file') !== null) {
            $this->response->setStatus(400);
            return $this->response;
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

        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        $this->response->getBody()->write(json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]));
        return $this->response;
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
