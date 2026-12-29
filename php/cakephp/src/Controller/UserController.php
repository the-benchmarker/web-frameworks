<?php

namespace App\Controller;

use Cake\Controller\Controller;
use Cake\Http\Response;

class UserController extends Controller
{
    public function view(string $id): Response
    {
        // CakePHP decodes route parameters before they reach the action
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return $this->response->withStatus(400);
        }

        return $this->response
            ->withType('application/json')
            ->withStringBody(json_encode(['id' => $id]));
    }

    public function add(): Response
    {
        return $this->response;
    }
}
