<?php

class UserController extends Yaf_Controller_Abstract
{
    public function indexAction()
    {
    }

    public function showAction($id = '')
    {
        // The router matches the raw (still percent-encoded) request path.
        $id = urldecode((string) $id);
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            http_response_code(400);
            return;
        }

        $this->getResponse()->setHeader('Content-Type', 'application/json');
        $this->getResponse()->setBody(json_encode(['id' => $id]));
    }
}
