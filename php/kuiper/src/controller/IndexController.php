<?php

namespace app\controller;

use kuiper\web\attribute\Controller;
use kuiper\web\controller\AbstractController;
use kuiper\web\attribute\GetMapping;
use kuiper\web\attribute\PostMapping;
use Psr\Http\Message\UploadedFileInterface;

#[Controller]
class IndexController extends AbstractController
{
    #[GetMapping("/")]
    public function index(): void
    {
    }

    #[GetMapping("/user/{id:\\d+}")]
    public function userGet(string $id)
    {
        // Slim decodes the path before matching the route
        if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->getResponse()->withStatus(400);
        }
        $response = $this->getResponse();
        $response->getBody()->write(json_encode(['id' => $id]));

        return $response->withHeader('Content-Type', 'application/json');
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
            return $this->getResponse()->withStatus(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ('seed' !== $name || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->getResponse()->withStatus(400);
        }
        $response = $this->getResponse();
        $response->getBody()->write(json_encode(array_fill(0, 100, ['seed' => $seed])));

        return $response->withHeader('Content-Type', 'application/json');
    }

    #[PostMapping("/deserialization")]
    public function deserialization()
    {
        $request = $this->getRequest();
        $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->getResponse()->withStatus(415);
        }
        if ('' !== $request->getUri()->getQuery()) {
            return $this->getResponse()->withStatus(400);
        }
        try {
            $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $e) {
            return $this->getResponse()->withStatus(400);
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return $this->getResponse()->withStatus(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $this->getResponse()->withStatus(400);
            }
            $checksum += (int) $item->id;
        }
        $response = $this->getResponse();
        $response->getBody()->write(json_encode(['count' => count($data->items), 'checksum' => $checksum]));

        return $response->withHeader('Content-Type', 'application/json');
    }

    #[PostMapping("/upload")]
    public function upload()
    {
        $request = $this->getRequest();
        $contentType = $request->getHeaderLine('Content-Type');
        if ('multipart/form-data' !== strtolower(trim(explode(';', $contentType, 2)[0]))) {
            return $this->getResponse()->withStatus(415);
        }
        if ('' !== $request->getUri()->getQuery()) {
            return $this->getResponse()->withStatus(400);
        }
        $boundary = $this->boundaryFromType($contentType);
        if (null === $boundary) {
            return $this->getResponse()->withStatus(400);
        }
        // The uploaded-file API keeps only the last part of a repeated name, so the
        // raw body is checked to enforce exactly one selected file part
        $file = $this->singleFilePart((string) $request->getBody(), $boundary);
        if (null === $file) {
            return $this->getResponse()->withStatus(400);
        }
        $uploaded = $request->getUploadedFiles()['file'] ?? null;
        if ($uploaded instanceof UploadedFileInterface && UPLOAD_ERR_OK === $uploaded->getError()
            && '' !== $uploaded->getClientFilename()) {
            $contents = (string) $uploaded->getStream();
        } else {
            $contents = $file['contents'];
        }
        $size = strlen($contents);
        $response = $this->getResponse();
        $response->getBody()->write(json_encode([
            'first_byte' => 0 === $size ? null : ord($contents[0]),
            'last_byte'  => 0 === $size ? null : ord($contents[$size - 1]),
            'checksum'   => hash('sha256', $contents),
        ]));

        return $response->withHeader('Content-Type', 'application/json');
    }

    /**
     * RFC 2046 boundary: 1-70 characters from a restricted set, null when missing or invalid
     */
    private function boundaryFromType(string $contentType): ?string
    {
        foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
            $pair = explode('=', $parameter, 2);
            if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
                $boundary = trim($pair[1]);
                if (str_starts_with($boundary, '"')) {
                    $boundary = substr($boundary, 1, -1);
                }

                return preg_match('/\A[A-Za-z0-9\'()+_,.\/:=? -]{1,70}\z/D', $boundary) ? $boundary : null;
            }
        }

        return null;
    }

    /**
     * The single selected file part named "file" of a multipart body, null when invalid.
     * Parts with filename="" are unselected inputs and are ignored, a text field named
     * "file" or a repeated selected file part make the body invalid.
     */
    private function singleFilePart(string $body, string $boundary): ?array
    {
        $open = '--' . $boundary;
        if (! str_starts_with($body, $open)) {
            return null;
        }
        $body = substr($body, strlen($open));
        if (str_starts_with($body, "\r\n")) {
            $body = substr($body, 2);
        }
        $parts = explode("\r\n" . $open, $body);
        $closing = array_pop($parts);
        if ("--\r\n" !== $closing && '--' !== $closing) {
            return null; // missing or malformed closing delimiter
        }
        $file = null;
        $count = 0;
        foreach ($parts as $part) {
            if (str_starts_with($part, "\r\n")) {
                $part = substr($part, 2);
            }
            $headerEnd = strpos($part, "\r\n\r\n");
            if (false === $headerEnd) {
                return null;
            }
            $headers = substr($part, 0, $headerEnd);
            $content = substr($part, $headerEnd + 4);
            if (! preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                return null;
            }
            if (! preg_match('/\bname="file"/i', $headers)) {
                continue; // other form fields are ignored
            }
            if (! preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
                return null; // a text field cannot supply the file
            }
            if ('' === $match[1]) {
                continue; // unselected file input
            }
            $count++;
            $file = ['filename' => $match[1], 'contents' => $content];
        }

        return 1 === $count && null !== $file ? $file : null;
    }
}
