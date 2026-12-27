<?php

declare(strict_types=1);

namespace App\Responses;

use Nette\Application\IResponse;
use Nette\Http\IRequest;
use Nette\Http\IResponse as HttpResponse;

final class ErrorResponse implements IResponse
{
    public function __construct(
        private readonly int $code,
    ) {
    }

    public function send(IRequest $httpRequest, HttpResponse $httpResponse): void
    {
        $httpResponse->setCode($this->code);
    }
}
