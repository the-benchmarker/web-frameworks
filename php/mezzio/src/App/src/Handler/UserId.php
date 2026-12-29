<?php

namespace App\Handler;

use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Server\MiddlewareInterface;
use Psr\Http\Server\RequestHandlerInterface;
use Laminas\Diactoros\Response\JsonResponse;
use Laminas\Diactoros\Response\TextResponse;

class UserId implements MiddlewareInterface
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
        // The FastRoute router rawurldecodes the path before matching
        $id = $request->getAttribute('id');
        if (!is_string($id) || !preg_match('/\A[0-9]{8}\z/D', $id)) {
            return (new TextResponse('', 400))->withHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        }

        return (new JsonResponse(['id' => $id]))->withHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
    }
}
