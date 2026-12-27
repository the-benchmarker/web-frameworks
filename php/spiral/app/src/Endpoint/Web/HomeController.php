<?php

declare(strict_types=1);

namespace App\Endpoint\Web;

use Psr\Http\Message\ResponseFactoryInterface;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Spiral\Router\Annotation\Route;

/**
 * Simple home page controller. It renders home page template and also provides
 * an example of exception page.
 */
final class HomeController
{
    #[Route(route: '/', name: 'index', methods: "GET")]
    public function index(): string
    {
        return '';
    }

    #[Route(route: '/user', name: 'create_user', methods: 'POST')]
    public function create_user($id = null): string
    {
        return '';
    }

    #[Route(route: '/user/<id>', name: 'show_user', methods: 'GET')]
    public function show_user($id, ResponseFactoryInterface $responseFactory): array|ResponseInterface
    {
        // The router matches the raw (still percent-encoded) request path.
        $id = urldecode((string) $id);
        if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $responseFactory->createResponse(400);
        }

        return ['id' => $id];
    }

    #[Route(route: '/serialization', name: 'serialization', methods: 'GET')]
    public function serialization(ServerRequestInterface $request, ResponseFactoryInterface $responseFactory): array|ResponseInterface
    {
        $query = $request->getUri()->getQuery();
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return $responseFactory->createResponse(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $responseFactory->createResponse(400);
        }

        return array_fill(0, 100, ['seed' => $seed]);
    }

    #[Route(route: '/deserialization', name: 'deserialization', methods: 'POST')]
    public function deserialization(ServerRequestInterface $request, ResponseFactoryInterface $responseFactory): array|ResponseInterface
    {
        $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $responseFactory->createResponse(415);
        }
        if ($request->getUri()->getQuery() !== '') {
            return $responseFactory->createResponse(400);
        }
        try {
            $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return $responseFactory->createResponse(400);
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return $responseFactory->createResponse(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $responseFactory->createResponse(400);
            }
            $checksum += (int) $item->id;
        }

        return ['count' => count($data->items), 'checksum' => $checksum];
    }

    #[Route(route: '/upload', name: 'upload', methods: 'POST')]
    public function upload(ServerRequestInterface $request, ResponseFactoryInterface $responseFactory): array|ResponseInterface
    {
        $contentType = $request->getHeaderLine('Content-Type');
        if (strtolower(trim(explode(';', $contentType, 2)[0])) !== 'multipart/form-data') {
            return $responseFactory->createResponse(415);
        }
        $boundary = $this->boundaryFromType($contentType);
        if ($boundary === null) {
            return $responseFactory->createResponse(400);
        }
        // A query parameter cannot supply the file, but unrelated query parameters are allowed.
        foreach (explode('&', $request->getUri()->getQuery()) as $part) {
            $pair = explode('=', $part, 2);
            if (urldecode($pair[0]) === 'file') {
                return $responseFactory->createResponse(400);
            }
        }
        // The framework file API keeps only the last part of a repeated name, so the
        // raw body is checked to enforce exactly one selected file part.
        $file = $this->singleFilePart((string) $request->getBody(), $boundary);
        if ($file === null) {
            return $responseFactory->createResponse(400);
        }
        $contents = $file['contents'];
        $size = strlen($contents);

        return [
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ];
    }

    /**
     * The boundary parameter of the content type, null when missing or not RFC 2046 valid.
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
        if ($boundary === null || ! preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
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
        $delimiter = "\r\n--" . $boundary;
        // The first delimiter opens the body, so it has no leading CRLF.
        $position = str_starts_with($body, '--' . $boundary) ? -2 : strpos($body, $delimiter);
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
            if (! preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                return null;
            }
            // Other form fields are irrelevant, only parts named "file" are examined.
            if (preg_match('/\bname="file"/i', $headers)) {
                if (! preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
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
