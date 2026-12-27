<?php

namespace App\Controllers;

class User extends BaseController
{
    public function list()
    {
        return '';
    }

    public function view($id)
    {
        // The router urldecodes the path before matching, so $id is already decoded
        if (!is_string($id) || !preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->response->setStatusCode(400);
        }

        return $this->response->setJSON(['id' => $id]);
    }
}
