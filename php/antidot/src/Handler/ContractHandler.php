<?php

declare(strict_types=1);

namespace App\Handler;

use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use Psr\Http\Server\RequestHandlerInterface;
use Nyholm\Psr7\Response;

require_once dirname(__DIR__, 2) . '/Contract.php';

final class ContractHandler implements RequestHandlerInterface
{
    public function handle(ServerRequestInterface $request): ResponseInterface
    {
        [$route, $id] = \Contract::route($request->getMethod(), $request->getUri()->getPath());
        if ($route === 'user') $id = $request->getAttribute('id');
        return \Contract::psr($request, new Response(), $route, $id);
    }
}
