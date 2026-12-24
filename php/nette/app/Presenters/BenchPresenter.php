<?php

declare(strict_types=1);

namespace App\Presenters;

use Nette\Application\IPresenter;
use Nette\Application\IResponse;
use Nette\Application\Request;
use Nette\Http\IRequest;
use Nette\Http\IResponse as HttpResponse;

require_once dirname(__DIR__, 2) . '/Contract.php';

final class BenchPresenter implements IPresenter
{
    public function run(Request $request): IResponse
    {
        $action = $request->getParameter('action');
        $method = $request->getMethod();
        $allowed = ['empty' => 'GET', 'create' => 'POST', 'user' => 'GET', 'serialize' => 'GET',
            'deserialize' => 'POST', 'upload' => 'POST'];
        if (!isset($allowed[$action]) || $allowed[$action] !== $method) {
            $result = [404, [], ''];
        } else {
            $result = \Contract::globals($action === 'create' ? 'empty' : $action, $request->getParameter('id'));
        }
        return new class($result) implements IResponse {
            public function __construct(private array $result) {}
            public function send(IRequest $httpRequest, HttpResponse $httpResponse): void
            {
                [$status, $headers, $body] = $this->result;
                $httpResponse->setCode($status);
                foreach ($headers as $name => $value) $httpResponse->setHeader($name, $value);
                echo $body;
            }
        };
    }
}
