<?php

namespace app\controller;

use kuiper\web\attribute\Controller;
use kuiper\web\controller\AbstractController;
use kuiper\web\attribute\GetMapping;
use kuiper\web\attribute\PostMapping;

#[Controller]
class IndexController extends AbstractController
{
    private function withDate($response)
    {
        return $response->withHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
    }

    #[GetMapping("/")]
    public function index(): void
    {
    }

    #[GetMapping("/user/{id:\\d+}")]
    public function userGet(string $id)
    {
        // Validate the raw path because the route parameter may be normalized.
        $path = $this->getRequest()->getUri()->getPath();
        $id = rawurldecode(substr($path, strlen('/user/')));
        if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->withDate($this->getResponse()->withStatus(400));
        }
        $response = $this->getResponse();
        $response->getBody()->write(json_encode(['id' => $id]));

        return $this->withDate($response->withHeader('Content-Type', 'application/json'));
    }

    #[PostMapping("/user")]
    public function userCreate(): void
    {
    }

    #[GetMapping("/serialization")]
    public function serialization()
    {
        // Validate the raw query string to detect repeated or encoded parameter names
        $parts = explode('&', $this->getRequest()->getUri()->getQuery());
        if (1 !== count($parts)) {
            return $this->withDate($this->getResponse()->withStatus(400));
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ('seed' !== $name || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->withDate($this->getResponse()->withStatus(400));
        }
        $response = $this->getResponse();
        $response->getBody()->write(json_encode(array_fill(0, 100, ['seed' => $seed])));

        return $this->withDate($response->withHeader('Content-Type', 'application/json'));
    }

    #[PostMapping("/deserialization")]
    public function deserialization()
    {
        $request = $this->getRequest();
        $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->withDate($this->getResponse()->withStatus(415));
        }
        if ('' !== $request->getUri()->getQuery()) {
            return $this->withDate($this->getResponse()->withStatus(400));
        }
        try {
            $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $e) {
            return $this->withDate($this->getResponse()->withStatus(400));
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return $this->withDate($this->getResponse()->withStatus(400));
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $this->withDate($this->getResponse()->withStatus(400));
            }
            $checksum += (int) $item->id;
        }
        $response = $this->getResponse();
        $response->getBody()->write(json_encode(['count' => count($data->items), 'checksum' => $checksum]));

        return $this->withDate($response->withHeader('Content-Type', 'application/json'));
    }

    #[PostMapping("/upload")]
    public function upload()
    {
        $request = $this->getRequest();
        $contentType = $request->getHeaderLine('Content-Type');
        if ('multipart/form-data' !== strtolower(trim(explode(';', $contentType, 2)[0]))) {
            return $this->withDate($this->getResponse()->withStatus(415));
        }
        $boundary = $this->boundaryFromType($contentType);
        if (null === $boundary) {
            return $this->withDate($this->getResponse()->withStatus(400));
        }
        // The uploaded-file API keeps only the last part of a repeated name, so the
        // raw body is checked to enforce exactly one selected file part
        $file = $this->singleFilePart((string) $request->getBody(), $boundary);
        if (null === $file) {
            return $this->withDate($this->getResponse()->withStatus(400));
        }
        $contents = $file['contents'];
        $size = strlen($contents);
        $response = $this->getResponse();
        $response->getBody()->write(json_encode([
            'first_byte' => 0 === $size ? null : ord($contents[0]),
            'last_byte'  => 0 === $size ? null : ord($contents[$size - 1]),
            'checksum'   => hash('sha256', $contents),
        ]));

        return $this->withDate($response->withHeader('Content-Type', 'application/json'));
    }

    /**
     * RFC 2046 boundary: 1-70 bchars without a trailing space, null when missing or invalid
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
