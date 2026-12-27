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
        $id = urldecode($id); // The router matches the raw (encoded) path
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
        // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space.
        if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
            $this->response->code(400);
            return '';
        }
        // PHP's own multipart parser drops unselected parts and keeps only the last
        // part of a repeated name, so enable_post_data_reading is off (see
        // config.yaml) and the raw body is checked here instead.
        $file = $this->singleFilePart((string) $this->request->input(), $boundary);
        if ($file === null) {
            $this->response->code(400);
            return '';
        }
        $contents = $file['contents'];
        $size = strlen($contents);

        $this->response->header('Content-Type', 'application/json');
        return json_encode([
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
        if ($position === false) {
            return null;
        }
        $file = null;

        while (true) {
            $position += strlen($delimiter);
            if (substr($body, $position, 2) === '--') {
                // Closing delimiter: only optional CRLF and epilogue may follow.
                $rest = substr($body, $position + 2);
                if ($rest !== '' && !str_starts_with($rest, "\r\n")) {
                    return null; // trailing garbage after closing delimiter
                }
                return $file;
            }
            if (substr($body, $position, 2) !== "\r\n") {
                return null;
            }
            $position += 2;
            $headersEnd = strpos($body, "\r\n\r\n", $position);
            if ($headersEnd === false) {
                return null;
            }
            $headers = substr($body, $position, $headersEnd - $position);
            if (!preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                return null;
            }
            $contentStart = $headersEnd + 4;
            // Find the next real delimiter: \r\n--boundary followed by CRLF or --.
            $next = false;
            $searchFrom = $contentStart;
            while (($candidate = strpos($body, $delimiter, $searchFrom)) !== false) {
                $after = $candidate + strlen($delimiter);
                $tag = substr($body, $after, 2);
                if ($tag === "\r\n" || $tag === '--') {
                    $next = $candidate;
                    break;
                }
                $searchFrom = $candidate + 1;
            }
            if ($next === false) {
                return null; // missing closing delimiter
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
                        'contents' => substr($body, $contentStart, $next - $contentStart),
                    ];
                }
            }
            $position = $next;
        }
    }
}
