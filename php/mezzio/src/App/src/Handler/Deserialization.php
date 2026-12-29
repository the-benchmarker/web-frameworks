<?php

namespace App\Handler;

use JsonException;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Server\MiddlewareInterface;
use Psr\Http\Server\RequestHandlerInterface;
use Laminas\Diactoros\Response\JsonResponse;
use Laminas\Diactoros\Response\TextResponse;

class Deserialization implements MiddlewareInterface
{
    /**
     * Process an incoming server request.
     *
     * Processes an incoming server request in order to produce a response.
     * If unable to produce the response itself, it may delegate to the provided
     * request handler to do so.
     */
    public function process(ServerRequestInterface $request, RequestHandlerInterface $handler): ResponseInterface
    {
        $date = gmdate('D, d M Y H:i:s') . ' GMT';
        $type = strtolower(trim(explode(';', $request->getHeaderLine('Content-Type'), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return (new TextResponse('', 415))->withHeader('Date', $date);
        }
        if ($request->getUri()->getQuery() !== '') {
            return (new TextResponse('', 400))->withHeader('Date', $date);
        }
        try {
            $data = json_decode((string)$request->getBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $error) {
            return (new TextResponse('', 400))->withHeader('Date', $date);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return (new TextResponse('', 400))->withHeader('Date', $date);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                return (new TextResponse('', 400))->withHeader('Date', $date);
            }
            $checksum += (int)$item->id;
        }

        return (new JsonResponse(['count' => count($data->items), 'checksum' => $checksum]))->withHeader('Date', $date);
    }
}
