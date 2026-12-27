<?php

class UserController extends Yaf_Controller_Abstract
{
    public function indexAction()
    {
        if ($_SERVER['REQUEST_METHOD'] !== 'POST') {
            http_response_code(404);
        }
    }

    public function showAction($id = '')
    {
        if ($_SERVER['REQUEST_METHOD'] !== 'GET') {
            http_response_code(404);
            return;
        }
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
