<?php

namespace app\controller;

use support\Request;
use support\Response;

class User
{
    public function index(Request $request)
    {
        return $this->respond();
    }

    public function view(Request $request, $id)
    {
        $id = rawurldecode((string)$id);
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->respond(400);
        }

        return $this->json(['id' => $id]);
    }

    public function create(Request $request)
    {
        return $this->respond();
    }

    public function serialization(Request $request)
    {
        // Validate the raw query string to detect repeated or
        // percent-encoded parameter names before they are collapsed.
        $parts = explode('&', $request->queryString());
        if (count($parts) !== 1) {
            return $this->respond(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->respond(400);
        }

        return $this->json(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserialization(Request $request)
    {
        $contentType = (string)$request->header('content-type', '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->respond(415);
        }
        if ($request->queryString() !== '') {
            return $this->respond(400);
        }
        try {
            $data = json_decode($request->rawBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return $this->respond(400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return $this->respond(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                return $this->respond(400);
            }
            $checksum += (int)$item->id;
        }

        return $this->json(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function upload(Request $request)
    {
        $contentType = (string)$request->header('content-type', '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $this->respond(415);
        }
        $boundary = $this->boundaryFromType($contentType);
        if ($boundary === null) {
            return $this->respond(400);
        }
        // A query parameter cannot supply the file, but unrelated query parameters are allowed.
        foreach (explode('&', $request->queryString()) as $part) {
            $pair = explode('=', $part, 2);
            if (urldecode($pair[0]) === 'file') {
                return $this->respond(400);
            }
        }
        // Workerman's multipart parser keeps only the last part of a repeated name and
        // drops unselected parts, so the raw body is validated here instead.
        $file = $this->singleFilePart($request->rawBody(), $boundary);
        if ($file === null) {
            return $this->respond(400);
        }
        $contents = $file['contents'];
        $size = strlen($contents);

        return $this->json([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }

    /**
     * Creates a response with the Date header required by the benchmark contract
     * (Workerman, which webman runs on, does not add one itself).
     */
    private function respond(int $status = 200, array $headers = [], string $body = ''): Response
    {
        $headers['Date'] = gmdate('D, d M Y H:i:s') . ' GMT';

        return new Response($status, $headers, $body);
    }

    private function json(array $data): Response
    {
        return $this->respond(200, ['Content-Type' => 'application/json'], json_encode($data, JSON_THROW_ON_ERROR));
    }

    /**
     * The boundary parameter of a multipart Content-Type header, null when it is
     * missing or not a valid RFC 2046 boundary.
     */
    private function boundaryFromType(string $contentType): ?string
    {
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
            return null;
        }

        return $boundary;
    }

    /**
     * The only selected file part of the "file" field, null for a malformed body,
     * a text "file" field, or anything but exactly one selected file.
     */
    private function singleFilePart(string $body, string $boundary): ?array
    {
        $delimiter = "\r\n--".$boundary;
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
}
