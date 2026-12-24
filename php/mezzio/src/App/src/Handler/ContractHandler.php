<?php

declare(strict_types=1);

namespace App\Handler;

use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Server\MiddlewareInterface;
use Psr\Http\Server\RequestHandlerInterface;
use Laminas\Diactoros\Response;

require_once dirname(__DIR__, 4) . '/Contract.php';

final class ContractHandler implements MiddlewareInterface
{
    public function process(ServerRequestInterface $request, RequestHandlerInterface $handler): ResponseInterface
    {
        [$route, $id] = \Contract::route($request->getMethod(), $request->getUri()->getPath());
        if ($route === 'user') $id = $request->getAttribute('id');
        return \Contract::psr($request, new Response(), $route, $id);
    }
}
