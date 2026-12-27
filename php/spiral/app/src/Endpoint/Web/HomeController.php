<?php

declare(strict_types=1);

namespace App\Endpoint\Web;

use Psr\Http\Message\ResponseFactoryInterface;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Message\UploadedFileInterface;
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
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $responseFactory->createResponse(415);
        }
        if ($request->getUri()->getQuery() !== '') {
            return $responseFactory->createResponse(400);
        }
        if (! $this->isValidBoundary($contentType)) {
            return $responseFactory->createResponse(400);
        }
        $file = $request->getUploadedFiles()['file'] ?? null;
        $parsedBody = $request->getParsedBody();
        // A text field named "file" must not stand in for the uploaded file.
        if (! $file instanceof UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
            || $file->getClientFilename() === ''
            || (is_array($parsedBody) && array_key_exists('file', $parsedBody))) {
            return $responseFactory->createResponse(400);
        }
        $stream = $file->getStream();
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        while (! $stream->eof()) {
            $chunk = $stream->read(65536);
            if ($chunk !== '') {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }

        return ['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)];
    }

    /**
     * Validate the multipart boundary parameter against RFC 2046 bchars.
     */
    private function isValidBoundary(string $contentType): bool
    {
        if (! preg_match('/;\s*boundary\s*=\s*(?:"([^"]*)"|([^;]*))/i', $contentType, $matches)) {
            return false;
        }
        $boundary = $matches[1] !== '' ? $matches[1] : trim($matches[2] ?? '');
        if ($boundary === '' || str_ends_with($boundary, ' ')) {
            return false;
        }

        return (bool) preg_match('/\A[0-9A-Za-z\'()+_,.\/:=? -]+\z/D', $boundary);
    }
}
