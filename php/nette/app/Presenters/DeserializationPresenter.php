<?php

declare(strict_types=1);

namespace App\Presenters;

use App\Responses\ErrorResponse;
use JsonException;
use Nette\Application\IPresenter;
use Nette\Application\IResponse;
use Nette\Application\Request;
use Nette\Application\Responses\JsonResponse;

final class DeserializationPresenter implements IPresenter
{
    public function run(Request $request): IResponse
    {
        if (!$request->isMethod('POST')) {
            return new ErrorResponse(404);
        }
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return new ErrorResponse(415);
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return new ErrorResponse(400);
        }
        try {
            $data = json_decode((string)file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $error) {
            return new ErrorResponse(400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return new ErrorResponse(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                return new ErrorResponse(400);
            }
            $checksum += (int)$item->id;
        }

        return new JsonResponse(['count' => count($data->items), 'checksum' => $checksum]);
    }
}
