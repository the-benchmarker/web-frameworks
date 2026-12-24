<?php

namespace App\Controllers;

use Framework\MVC\Controller;

require_once dirname(__DIR__, 2) . '/Contract.php';

final class Benchmark extends Controller
{
    public function empty()
    {
        \Contract::emit('empty');
        return '';
    }

    public function user($id)
    {
        \Contract::emit('user', (string) $id);
        return '';
    }

    public function serialize()
    {
        \Contract::emit('serialize');
        return '';
    }

    public function deserialize()
    {
        \Contract::emit('deserialize');
        return '';
    }

    public function upload()
    {
        \Contract::emit('upload');
        return '';
    }

}
