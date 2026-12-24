<?php

class Bootstrap extends Yaf_Bootstrap_Abstract
{
    public function _initView(Yaf_Dispatcher $dispatcher)
    {
        $dispatcher->disableView();
    }

    public function _initRoute(Yaf_Dispatcher $dispatcher)
    {
        $router = $dispatcher->getRouter();
        foreach ([
            'user' => ['/user/:id', 'User', 'show'],
            'serialization' => ['/serialization', 'Bench', 'serialize'],
            'deserialization' => ['/deserialization', 'Bench', 'deserialize'],
            'upload' => ['/upload', 'Bench', 'upload'],
        ] as $name => [$path, $controller, $action]) {
            $router->addRoute($name, new Yaf_Route_Rewrite($path, ['controller' => $controller, 'action' => $action]));
        }
    }
}
