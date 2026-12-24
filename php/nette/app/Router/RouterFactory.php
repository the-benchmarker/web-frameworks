<?php

declare(strict_types=1);

namespace App\Router;

use Nette\Application\Routers\RouteList;

final class RouterFactory
{
    public static function createRouter(): RouteList
    {
        $router = new RouteList();
        $router->addRoute('', ['presenter' => 'Bench', 'action' => 'empty']);
        $router->addRoute('user/<id>', ['presenter' => 'Bench', 'action' => 'user']);
        $router->addRoute('serialization', ['presenter' => 'Bench', 'action' => 'serialize']);
        $router->addRoute('deserialization', ['presenter' => 'Bench', 'action' => 'deserialize']);
        $router->addRoute('upload', ['presenter' => 'Bench', 'action' => 'upload']);
        $router->addRoute('user', ['presenter' => 'Bench', 'action' => 'create']);
        return $router;
    }
}
