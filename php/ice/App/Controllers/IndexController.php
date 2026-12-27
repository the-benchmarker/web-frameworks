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
        // RFC 2046 boundary: 1-70 bchars, no trailing space
        $boundary = null;
        foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
            $pair = explode('=', $parameter, 2);
            if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
                $boundary = trim($pair[1]);
                if (strlen($boundary) >= 2 && '"' === $boundary[0] && str_ends_with($boundary, '"')) {
                    $boundary = substr($boundary, 1, -1);
                }
                break;
            }
        }
        if (null === $boundary || ! preg_match("/\A[0-9A-Za-z'()+_,.\/:?-](?:[0-9A-Za-z'()+_,.\/:? -]{0,68}[0-9A-Za-z'()+_,.\/:?-])?\z/", $boundary)) {
            return $this->error(400);
        }
        // PHP's own multipart parser drops unselected parts and keeps only the last
        // part of a repeated name, so enable_post_data_reading is off (see
        // config.yaml) and the raw body is checked here instead.
        $file = $this->singleFilePart((string) file_get_contents('php://input'), $boundary);
        if (null === $file) {
            return $this->error(400);
        }
        $contents = $file['contents'];
        $size = strlen($contents);
        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setContent(json_encode([
            'first_byte' => 0 === $size ? null : ord($contents[0]),
            'last_byte' => 0 === $size ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]));

        return $this->response;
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
