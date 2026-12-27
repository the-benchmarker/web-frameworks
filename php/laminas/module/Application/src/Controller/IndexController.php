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
        $boundary = null;
        foreach (array_slice(explode(';', $this->contentType()), 1) as $parameter) {
            $pair = explode('=', $parameter, 2);
            if (count($pair) === 2 && strtolower(trim($pair[0])) === 'boundary') {
                $boundary = trim($pair[1]);
                if (strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"')) {
                    $boundary = substr($boundary, 1, -1);
                }
                break;
            }
        }
        // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space.
        if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?-](?:[0-9A-Za-z'()+_,.\/:? -]{0,68}[0-9A-Za-z'()+_,.\/:?-])?\z/", $boundary)) {
            return $this->getResponse()->setStatusCode(400);
        }
        // PHP's own multipart parser drops unselected parts and keeps only the last
        // part of a repeated name, so enable_post_data_reading is off (see
        // config.yaml) and the raw body is checked here instead.
        $file = $this->singleFilePart($this->getRequest()->getContent(), $boundary);
        if ($file === null) {
            return $this->getResponse()->setStatusCode(400);
        }
        $contents = $file['contents'];
        $size = strlen($contents);

        return $this->jsonResponse([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }

    /**
     * The single selected file part named "file" of a multipart body, null when the
     * body is malformed, a text field supplies "file", or more than one file part is
     * selected. Parts with filename="" are unselected inputs and are ignored.
     */
    private function singleFilePart(string $body, string $boundary): ?array
    {
        $delimiter = "\r\n--".$boundary;
        // The first delimiter opens the body, so it has no leading CRLF.
        $position = str_starts_with($body, '--'.$boundary) ? -2 : strpos($body, $delimiter);
        $file = null;

        while ($position !== false) {
            $position += strlen($delimiter);
            if (substr($body, $position, 2) === '--') {
                return $file;
            }
            if (substr($body, $position, 2) !== "\r\n") {
                return null;
            }
            $headersEnd = strpos($body, "\r\n\r\n", $position);
            $next = strpos($body, $delimiter, $position);
            if ($headersEnd === false || $next === false || $next < $headersEnd) {
                return null;
            }
            $headers = substr($body, $position + 2, $headersEnd - $position - 2);
            if (!preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                return null;
            }
            // Other form fields are irrelevant, only parts named "file" are examined.
            if (preg_match('/\bname="file"/i', $headers)) {
                if (!preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
                    return null; // a text field cannot supply the file
                }
                if ($match[1] !== '') {
                    if ($file !== null) {
                        return null; // a repeated selected file part
                    }
                    $file = [
                        'filename' => $match[1],
                        'contents' => substr($body, $headersEnd + 4, $next - $headersEnd - 4),
                    ];
                }
            }
            $position = $next;
        }

        return null; // missing or malformed closing delimiter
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
