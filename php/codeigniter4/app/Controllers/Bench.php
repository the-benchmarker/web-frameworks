<?php

namespace App\Controllers;

require_once dirname(__DIR__, 2) . '/Contract.php';

class Bench extends BaseController
{
    private function reply(string $route, ?string $id = null)
    {
        [$status, $headers, $body] = \Contract::globals($route, $id);
        $response = $this->response->setStatusCode($status)->setBody($body);
        foreach ($headers as $name => $value) $response->setHeader($name, $value);
        return $response;
    }
    public function empty() { return $this->reply('empty'); }
    public function user(string $id) { return $this->reply('user', $id); }
    public function serialize() { return $this->reply('serialize'); }
    public function deserialize() { return $this->reply('deserialize'); }
    public function upload() { return $this->reply('upload'); }
}
