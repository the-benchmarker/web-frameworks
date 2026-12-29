<?php

namespace App\Controllers;

use Framework\MVC\Controller;

final class User extends Controller
{
    public function show(string $id)
    {
        $id = rawurldecode($id);
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->response->setStatus(400)->setBody('');
        }

        return $this->response->setJson(['id' => $id]);
    }

    public function create()
    {
        return $this->response->setBody('');
    }
}
