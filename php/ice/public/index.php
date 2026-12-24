<?php

$di = new \Ice\Di();
$di->loader->addNamespace('App', __DIR__ . '/../App')->register();
$di->dispatcher->setNamespace('App');
$di->router->setRoutes([
    ['GET', '/', [], ['action' => 'index']],
    ['GET', '/user/{id}', [], ['action' => 'user']],
    ['POST', '/user', [], ['action' => 'user']],
    ['GET', '/serialization', [], ['action' => 'serialization']],
    ['POST', '/deserialization', [], ['action' => 'deserialization']],
    ['POST', '/upload', [], ['action' => 'upload']],
]);
$app = new \Ice\Mvc\App($di);
echo $app->handle();
