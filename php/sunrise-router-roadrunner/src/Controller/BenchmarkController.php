<?php

declare(strict_types=1);

namespace App\Controller;

use Psr\Http\Message\ResponseFactoryInterface;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Message\UploadedFileInterface;
use Sunrise\Http\Router\Annotation\GetRoute;
use Sunrise\Http\Router\Annotation\PostRoute;

final readonly class BenchmarkController
{
    public function __construct(
        private ResponseFactoryInterface $responseFactory,
    ) {
    }

    #[GetRoute('home', '/')]
    public function home(): ResponseInterface
    {
        return $this->responseFactory->createResponse();
    }

    #[PostRoute('users.createUser', '/user')]
    public function createUser(): ResponseInterface
    {
        return $this->responseFactory->createResponse();
    }

    #[GetRoute('users.readUserById', '/user/{userId}')]
    public function readUserById(ServerRequestInterface $request): ResponseInterface
    {
        /** @var string $userId */
        $userId = $request->getAttribute('userId');

        // The router matches the percent-decoded request path.
        if (! preg_match('/\A[0-9]{8}\z/D', $userId)) {
            return $this->responseFactory->createResponse(400);
        }

        $response = $this->responseFactory->createResponse();
        $response->getBody()->write(json_encode(['id' => $userId]));

        return $response->withHeader('Content-Type', 'application/json');
    }

    #[GetRoute('serialization', '/serialization')]
    public function serialization(ServerRequestInterface $request): ResponseInterface
    {
        $query = $request->getUri()->getQuery();
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return $this->responseFactory->createResponse(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->responseFactory->createResponse(400);
        }

        $response = $this->responseFactory->createResponse();
        $response->getBody()->write(json_encode(array_fill(0, 100, ['seed' => $seed])));

        return $response->withHeader('Content-Type', 'application/json');
    }

    #[PostRoute('deserialization', '/deserialization')]
    public function deserialization(ServerRequestInterface $request): ResponseInterface
    {
        $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->responseFactory->createResponse(415);
        }
        if ($request->getUri()->getQuery() !== '') {
            return $this->responseFactory->createResponse(400);
        }
        try {
            $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return $this->responseFactory->createResponse(400);
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return $this->responseFactory->createResponse(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $this->responseFactory->createResponse(400);
            }
            $checksum += (int) $item->id;
        }

        $response = $this->responseFactory->createResponse();
        $response->getBody()->write(json_encode(['count' => count($data->items), 'checksum' => $checksum]));

        return $response->withHeader('Content-Type', 'application/json');
    }

    #[PostRoute('upload', '/upload')]
    public function upload(ServerRequestInterface $request): ResponseInterface
    {
        $contentType = $request->getHeaderLine('Content-Type');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $this->responseFactory->createResponse(415);
        }
        if ($request->getUri()->getQuery() !== '') {
            return $this->responseFactory->createResponse(400);
        }
        if (! $this->isValidBoundary($contentType)) {
            return $this->responseFactory->createResponse(400);
        }
        $file = $request->getUploadedFiles()['file'] ?? null;
        $parsedBody = $request->getParsedBody();
        // A text field named "file" must not stand in for the uploaded file.
        if (! $file instanceof UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
            || $file->getClientFilename() === ''
            || (is_array($parsedBody) && array_key_exists('file', $parsedBody))) {
            return $this->responseFactory->createResponse(400);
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

        $response = $this->responseFactory->createResponse();
        $response->getBody()->write(json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]));

        return $response->withHeader('Content-Type', 'application/json');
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
