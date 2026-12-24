<?php

namespace App\Controller;

use Cake\Controller\Controller;
use Cake\Http\Response;

require_once dirname(__DIR__, 2) . '/Contract.php';

class BenchController extends Controller
{
    private function reply(string $route, ?string $id = null): Response
    {
        return \Contract::psr($this->getRequest(), $this->getResponse(), $route, $id);
    }
    public function empty(): Response { return $this->reply('empty'); }
    public function user(string $id): Response { return $this->reply('user', $id); }
    public function serialize(): Response { return $this->reply('serialize'); }
    public function deserialize(): Response { return $this->reply('deserialize'); }
    public function upload(): Response { return $this->reply('upload'); }
}
