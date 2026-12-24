<?php

namespace ImiApp\ApiServer\Controller;

use Imi\Server\Http\Route\Annotation\Route;
use Imi\Server\Http\Route\Annotation\Action;
use Imi\Server\Http\Controller\HttpController;
use Imi\Server\Http\Route\Annotation\Controller;
use Imi\Server\Http\Message\Contract\IHttpResponse;

require_once dirname(__DIR__, 2) . '/Contract.php';

/** @Controller */
class IndexController extends HttpController
{
    private function respond(string $route, ?string $id = null): IHttpResponse
    {
        $request = $this->request;
        [$status, $headers, $body] = \Contract::psrResult($request, $route, $id);
        $response = $this->response->withStatus($status);
        foreach ($headers as $key => $value) $response = $response->withHeader($key, $value);
        $response->getBody()->write($body);
        return $response;
    }

    /**
     * @Action
     * @Route(url="/", method="GET")
     */
    public function index(): IHttpResponse
    {
        return $this->respond('empty');
    }

    /**
     * @Action
     * @Route(url="/user/{id}", method="GET")
     */
    public function user($id): IHttpResponse
    {
        return $this->respond('user', $id);
    }

    /**
     * @Action
     * @Route(url="/user", method="POST")
     */
    public function create(): IHttpResponse
    {
        return $this->respond('empty');
    }

    /**
     * @Action
     * @Route(url="/serialization", method="GET")
     */
    public function serialize(): IHttpResponse
    {
        return $this->respond('serialize');
    }

    /**
     * @Action
     * @Route(url="/deserialization", method="POST")
     */
    public function deserialize(): IHttpResponse
    {
        return $this->respond('deserialize');
    }

    /**
     * @Action
     * @Route(url="/upload", method="POST")
     */
    public function upload(): IHttpResponse
    {
        return $this->respond('upload');
    }
}
