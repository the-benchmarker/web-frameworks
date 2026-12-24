<?php

require_once dirname(__DIR__, 2) . '/Contract.php';

class UserController extends Yaf_Controller_Abstract
{
    public function indexAction()
    {
        $this->respond('empty');
    }

    public function showAction($id)
    {
        $this->respond('user', (string) $id);
    }

    private function respond(string $route, ?string $id = null): void
    {
        [$status, $headers, $body] = \Contract::globals($route, $id);
        http_response_code($status);
        foreach ($headers as $name => $value) $this->getResponse()->setHeader($name, $value);
        $this->getResponse()->setBody($body);
    }
}
