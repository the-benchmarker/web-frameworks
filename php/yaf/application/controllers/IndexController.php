<?php

class IndexController extends Yaf_Controller_Abstract
{
    public function indexAction()
    {
        if ($_SERVER['REQUEST_METHOD'] !== 'GET') {
            http_response_code(404);
        }
    }
}
