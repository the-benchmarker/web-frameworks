<?php

declare(strict_types=1);

namespace App\Presenters;

use App\Responses\ErrorResponse;
use Nette\Application\IPresenter;
use Nette\Application\IResponse;
use Nette\Application\Request;
use Nette\Application\Responses\JsonResponse;

final class SerializationPresenter implements IPresenter
{
    public function run(Request $request): IResponse
    {
        if (!$request->isMethod('GET')) {
            return new ErrorResponse(404);
        }
        // Nette parses the query string into parameters, so validate the raw query string
        $query = $_SERVER['QUERY_STRING'] ?? '';
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return new ErrorResponse(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return new ErrorResponse(400);
        }

        return new JsonResponse(array_fill(0, 100, ['seed' => $seed]));
    }
}
