<?php

declare(strict_types=1);

namespace App\Handler;

use Nyholm\Psr7\Response;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Server\RequestHandlerInterface;

class Deserialization implements RequestHandlerInterface
{
    public function handle(ServerRequestInterface $request): ResponseInterface
    {
        $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return new Response(415, ['Content-Type' => 'text/plain'], '');
        }
        if ($request->getUri()->getQuery() !== '') {
            return new Response(400, ['Content-Type' => 'text/plain'], '');
        }
        try {
            $data = json_decode((string) $request->getBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return new Response(400, ['Content-Type' => 'text/plain'], '');
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return new Response(400, ['Content-Type' => 'text/plain'], '');
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return new Response(400, ['Content-Type' => 'text/plain'], '');
            }
            $checksum += (int) $item->id;
        }

        return new Response(200, ['Content-Type' => 'application/json'], json_encode(['count' => count($data->items), 'checksum' => $checksum]));
    }
}
