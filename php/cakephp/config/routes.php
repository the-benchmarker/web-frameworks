<?php

use Cake\Routing\RouteBuilder;

return function (RouteBuilder $routes): void {
    $routes->scope('/', function (RouteBuilder $builder): void {
        $builder->get('/', ['controller' => 'Bench', 'action' => 'empty']);
        $builder->get('/user/{id}', ['controller' => 'Bench', 'action' => 'user'])->setPass(['id']);
        $builder->post('/user', ['controller' => 'Bench', 'action' => 'empty']);
        $builder->get('/serialization', ['controller' => 'Bench', 'action' => 'serialize']);
        $builder->post('/deserialization', ['controller' => 'Bench', 'action' => 'deserialize']);
        $builder->post('/upload', ['controller' => 'Bench', 'action' => 'upload']);
    });
};
