<?php

require_once dirname(__DIR__, 2) . '/Contract.php';

class BenchController extends Yaf_Controller_Abstract
{
    private function respond(string $route): void
    {
        [$status, $headers, $body] = \Contract::globals($route);
        http_response_code($status);
        foreach ($headers as $name => $value) $this->getResponse()->setHeader($name, $value);
        $this->getResponse()->setBody($body);
    }
    public function serializeAction() { $this->respond('serialize'); }
    public function deserializeAction() { $this->respond('deserialize'); }
    public function uploadAction() { $this->respond('upload'); }
}
