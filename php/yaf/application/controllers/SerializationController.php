<?php

class SerializationController extends Yaf_Controller_Abstract
{
    public function indexAction()
    {
        if ($_SERVER['REQUEST_METHOD'] !== 'GET') {
            http_response_code(404);
            return;
        }
        $query = $_SERVER['QUERY_STRING'] ?? '';
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            http_response_code(400);
            return;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            http_response_code(400);
            return;
        }

        $this->getResponse()->setHeader('Content-Type', 'application/json');
        $this->getResponse()->setBody(json_encode(array_fill(0, 100, ['seed' => $seed])));
    }
}
