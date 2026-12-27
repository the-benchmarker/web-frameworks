<?php

namespace App\Controllers;

use Framework\MVC\Controller;

final class Deserialization extends Controller
{
    public function create()
    {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->response->setStatus(415)->setBody('');
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return $this->response->setStatus(400)->setBody('');
        }
        try {
            $data = json_decode(file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return $this->response->setStatus(400)->setBody('');
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return $this->response->setStatus(400)->setBody('');
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $this->response->setStatus(400)->setBody('');
            }
            $checksum += (int) $item->id;
        }

        return $this->response->setJson(['count' => count($data->items), 'checksum' => $checksum]);
    }
}
