<?php

declare(strict_types=1);

namespace App\Presenters;

use App\Responses\ErrorResponse;
use Nette\Application\IPresenter;
use Nette\Application\IResponse;
use Nette\Application\Request;
use Nette\Application\Responses\JsonResponse;
use Nette\Application\Responses\TextResponse;

final class UserPresenter implements IPresenter
{
    public function run(Request $request): IResponse
    {
        $id = $request->getParameter('id');
        // Nette merges query parameters into the route parameters, so only a
        // path segment may supply the ID
        $path = (string)parse_url($_SERVER['REQUEST_URI'] ?? '', PHP_URL_PATH);
        if (!str_starts_with($path, '/user/')) {
            $id = null;
        }
        if ($id !== null && !$request->isMethod('GET')) {
            return new ErrorResponse(404);
        }
        if ($id === null) {
            // Route matching ignores the HTTP method; /user without an ID segment
            if ($request->isMethod('POST')) {
                return new TextResponse('');
            }

            return new ErrorResponse(400);
        }
        // The router rawurldecodes the path before matching
        if (!is_string($id) || !preg_match('/\A[0-9]{8}\z/D', $id)) {
            return new ErrorResponse(400);
        }

        return new JsonResponse(['id' => $id]);
    }
}
