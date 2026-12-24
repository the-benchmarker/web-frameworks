<?php

namespace App\Controllers;

use One\Http\Controller;

require_once dirname(__DIR__, 2) . '/Contract.php';

class IndexController extends Controller
{
    public function empty()
    {
        \Contract::emit('empty');
    }

    public function user($id)
    {
        \Contract::emit('user', rawurldecode((string) $id));
    }

    public function serialize()
    {
        \Contract::emit('serialize');
    }

    public function deserialize()
    {
        \Contract::emit('deserialize');
    }

    public function upload()
    {
        \Contract::emit('upload');
    }

}
