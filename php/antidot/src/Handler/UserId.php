<?php

declare(strict_types=1);

namespace App\Handler;

use Nyholm\Psr7\Response;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Server\RequestHandlerInterface;

class UserId implements RequestHandlerInterface
{
    public function handle(ServerRequestInterface $request): ResponseInterface
    {
        $id = rawurldecode((string) $request->getAttribute('id'));
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return new Response(400, ['Content-Type' => 'text/plain'], '');
        }

        return new Response(200, ['Content-Type' => 'application/json'], json_encode(['id' => $id]));
    }
}
