<?php

namespace App\Controller;

use Symfony\Component\HttpFoundation\Request;
use Symfony\Component\HttpFoundation\Response;

require_once dirname(__DIR__, 2) . '/Contract.php';

class ApplicationController
{
    public function index(Request $request): Response
    {
        return \Contract::foundation($request, 'empty');
    }

    public function user(Request $request, string $id): Response
    {
        return \Contract::foundation($request, 'user', $id);
    }

    public function create(Request $request): Response
    {
        return \Contract::foundation($request, 'empty');
    }

    public function serialize(Request $request): Response
    {
        return \Contract::foundation($request, 'serialize');
    }

    public function deserialize(Request $request): Response
    {
        return \Contract::foundation($request, 'deserialize');
    }

    public function upload(Request $request): Response
    {
        return \Contract::foundation($request, 'upload');
    }

}
