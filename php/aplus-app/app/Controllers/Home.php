<?php

namespace App\Controllers;

use Framework\MVC\Controller;

final class Home extends Controller
{
    public function index()
    {
        return $this->response->setBody('');
    }
}
