<?php

declare(strict_types=1);

namespace App\Handler;

use Nyholm\Psr7\Response;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Server\RequestHandlerInterface;

class Serialization implements RequestHandlerInterface
{
    public function handle(ServerRequestInterface $request): ResponseInterface
    {
        $query = $request->getUri()->getQuery();
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return new Response(400, ['Content-Type' => 'text/plain'], '');
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return new Response(400, ['Content-Type' => 'text/plain'], '');
        }

        return new Response(200, ['Content-Type' => 'application/json'], json_encode(array_fill(0, 100, ['seed' => $seed])));
    }
}
