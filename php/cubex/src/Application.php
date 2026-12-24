<?php

namespace App;

use Cubex\Controller\Controller;
use Symfony\Component\HttpFoundation\Response;

require_once dirname(__DIR__) . '/Contract.php';

class Application extends Controller
{
    protected function _generateRoutes()
    {
        yield self::_route('/user/{id}', 'user');
        yield self::_route('/user', 'user');
        yield self::_route('/serialization', 'serialization');
        yield self::_route('/deserialization', 'deserialization');
        yield self::_route('/upload', 'upload');
        yield self::_route('/', 'home');
    }

    private function respond(string $route, ?string $id = null): Response
    {
        $request = $this->request();
        return \Contract::foundation($request, $route, $id);
    }

    public function getHome(): Response
    {
        return $this->respond('empty');
    }

    public function postUser(): Response
    {
        return $this->respond('empty');
    }

    public function getUser(): Response
    {
        return $this->respond('user', $this->routeData()->get('id'));
    }

    public function getSerialization(): Response
    {
        return $this->respond('serialize');
    }

    public function postDeserialization(): Response
    {
        return $this->respond('deserialize');
    }

    public function postUpload(): Response
    {
        return $this->respond('upload');
    }
}
