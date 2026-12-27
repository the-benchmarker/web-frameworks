<?php

declare(strict_types=1);

namespace App\Handler;

use Nyholm\Psr7\Response;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Message\UploadedFileInterface;
use Psr\Http\Server\RequestHandlerInterface;

class Upload implements RequestHandlerInterface
{
    public function handle(ServerRequestInterface $request): ResponseInterface
    {
        $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
        if ($type !== 'multipart/form-data') {
            return new Response(415, ['Content-Type' => 'text/plain'], '');
        }
        if ($request->getUri()->getQuery() !== '') {
            return new Response(400, ['Content-Type' => 'text/plain'], '');
        }
        $file = $request->getUploadedFiles()['file'] ?? null;
        if (!$file instanceof UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
            || $file->getClientFilename() === '') {
            return new Response(400, ['Content-Type' => 'text/plain'], '');
        }
        $stream = $file->getStream();
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        while (!$stream->eof()) {
            $chunk = $stream->read(65536);
            if ($chunk !== '') {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }

        return new Response(200, ['Content-Type' => 'application/json'], json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]));
    }
}
