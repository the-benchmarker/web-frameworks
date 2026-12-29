<?php

namespace App\Controllers;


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
            $data = json_decode((string) $this->request->getBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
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
        $contentType = $this->request->getHeaderLine('Content-Type');
        if (strtolower(trim(explode(';', $contentType, 2)[0])) !== 'multipart/form-data') {
            return $this->response->setStatusCode(415);
        }
        $boundary = null;
        foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
            $pair = explode('=', $parameter, 2);
            if (count($pair) === 2 && strtolower(trim($pair[0])) === 'boundary') {
                $boundary = trim($pair[1]);
                if (strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"')) {
                    $boundary = substr($boundary, 1, -1);
                }
                break;
            }
        }
        // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space. bcharsnospace includes '='.
        if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
            return $this->response->setStatusCode(400);
        }
        // A query parameter named "file" cannot supply the file; unrelated parameters are allowed.
        $queryString = (string)$this->request->getServer('QUERY_STRING');
        if ($queryString !== '') {
            foreach (explode('&', $queryString) as $param) {
                $pair = explode('=', $param, 2);
                if (urldecode($pair[0]) === 'file') {
                    return $this->response->setStatusCode(400);
                }
            }
        }
        // The request does not pre-read multipart bodies, and PHP's multipart parser keeps
        // only the last part of a repeated name, so the raw body is read here (see config.yaml).
        $file = $this->singleFilePart((string)file_get_contents('php://input'), $boundary);
        if ($file === null) {
            return $this->response->setStatusCode(400);
        }
        $contents = $file['contents'];
        $size = strlen($contents);

        return $this->response->setJSON([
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
        $delimiter = "\r\n--" . $boundary;
        // The first delimiter opens the body, so it has no leading CRLF.
        $position = str_starts_with($body, '--' . $boundary) ? -2 : strpos($body, $delimiter);
        $file = null;

        while ($position !== false) {
            $position += strlen($delimiter);
            if (substr($body, $position, 2) === '--') {
                // Closing delimiter: only optional CRLF may follow, no trailing garbage.
                $rest = substr($body, $position + 2);
                if ($rest !== '' && $rest !== "\r\n") {
                    return null;
                }
                return $file;
            }
            if (substr($body, $position, 2) !== "\r\n") {
                return null;
            }
            $headersEnd = strpos($body, "\r\n\r\n", $position);
            if ($headersEnd === false) {
                return null;
            }
            // Find the next real delimiter, skipping delimiter-like bytes in content.
            $next = false;
            $searchPos = $position;
            while (($p = strpos($body, $delimiter, $searchPos)) !== false) {
                if ($p < $headersEnd) {
                    return null;
                }
                $after = substr($body, $p + strlen($delimiter), 2);
                if ($after === "\r\n" || $after === '--') {
                    $next = $p;
                    break;
                }
                $searchPos = $p + 1;
            }
            if ($next === false) {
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
}
