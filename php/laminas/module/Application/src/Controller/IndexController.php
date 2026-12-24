<?php

declare(strict_types=1);

namespace Application\Controller;

use Laminas\Mvc\Controller\AbstractActionController;

require_once dirname(__DIR__, 4) . '/Contract.php';

class IndexController extends AbstractActionController
{
    private function respond(string $route, ?string $id = null)
    {
        [$status, $headers, $body] = \Contract::globals($route, $id);
        $response = $this->getResponse();
        $response->setStatusCode($status);
        foreach ($headers as $key => $value) $response->getHeaders()->addHeaderLine($key, $value);
        return $response->setContent($body);
    }

    public function indexAction()
    {
        return $this->respond('empty');
    }

    public function userAction()
    {
        return $this->respond('user', $this->params()->fromRoute('id'));
    }

    public function createAction()
    {
        return $this->respond('empty');
    }

    public function serializeAction()
    {
        return $this->respond('serialize');
    }

    public function deserializeAction()
    {
        return $this->respond('deserialize');
    }

    public function uploadAction()
    {
        return $this->respond('upload');
    }
}
