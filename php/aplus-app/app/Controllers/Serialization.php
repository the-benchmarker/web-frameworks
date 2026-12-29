<?php

namespace App\Controllers;

use Framework\MVC\Controller;

final class Serialization extends Controller
{
    public function index()
    {
        $query = $_SERVER['QUERY_STRING'] ?? '';
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return $this->response->setStatus(400)->setBody('');
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->response->setStatus(400)->setBody('');
        }

        return $this->response->setJson(array_fill(0, 100, ['seed' => $seed]));
    }
}
