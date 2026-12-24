<?php

namespace Application;

use Laminas\Router\Http\Literal;
use Laminas\Router\Http\Segment;
use Laminas\ServiceManager\Factory\InvokableFactory;

return [
    'router' => ['routes' => [
        'index' => [
            'type' => Literal::class,
            'options' => ['route' => '/', 'defaults' => [
                'controller' => Controller\IndexController::class, 'action' => 'index',
            ]],
        ],
        'user' => [
            'type' => Segment::class,
            'options' => ['route' => '/user/:id', 'defaults' => [
                'controller' => Controller\IndexController::class, 'action' => 'user',
            ]],
        ],
        'create' => [
            'type' => Literal::class,
            'options' => ['route' => '/user', 'defaults' => [
                'controller' => Controller\IndexController::class, 'action' => 'create',
            ]],
        ],
        'serialize' => [
            'type' => Literal::class,
            'options' => ['route' => '/serialization', 'defaults' => [
                'controller' => Controller\IndexController::class, 'action' => 'serialize',
            ]],
        ],
        'deserialize' => [
            'type' => Literal::class,
            'options' => ['route' => '/deserialization', 'defaults' => [
                'controller' => Controller\IndexController::class, 'action' => 'deserialize',
            ]],
        ],
        'upload' => [
            'type' => Literal::class,
            'options' => ['route' => '/upload', 'defaults' => [
                'controller' => Controller\IndexController::class, 'action' => 'upload',
            ]],
        ],
    ]],
    'controllers' => ['factories' => [Controller\IndexController::class => InvokableFactory::class]],
];
