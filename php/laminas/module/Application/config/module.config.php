<?php

namespace Application;

use Laminas\Router\Http\Literal;
use Laminas\Router\Http\Segment;
use Laminas\ServiceManager\Factory\InvokableFactory;

return [
    'router' => [
        'routes' => [
            'home' => [
                'type' => Literal::class,
                'options' => [
                    'route'    => '/',
                    'defaults' => [
                        'controller' => Controller\IndexController::class,
                        'action'     => 'index',
                    ],
                ],
            ],
            // Laminas route matching ignores the HTTP method, so the literal
            // /user route must come before the optional-segment /user[/:id] route
            'user' => [
                'type' => Literal::class,
                'priority' => 10,
                'options' => [
                    'route' => '/user',
                    'defaults' => [
                        'controller' => Controller\IndexController::class,
                        'action' => 'user'
                    ]
                ]
            ],
            'user_id' => [
                'type'    => Segment::class,
                'options' => [
                    'route'    => '/user[/:id]',
                    'defaults' => [
                        'controller' => Controller\IndexController::class,
                        'action'     => 'userId',
                    ],
                ],
            ],
            'serialization' => [
                'type' => Literal::class,
                'options' => [
                    'route' => '/serialization',
                    'defaults' => [
                        'controller' => Controller\IndexController::class,
                        'action' => 'serialization'
                    ]
                ]
            ],
            'deserialization' => [
                'type' => Literal::class,
                'options' => [
                    'route' => '/deserialization',
                    'defaults' => [
                        'controller' => Controller\IndexController::class,
                        'action' => 'deserialization'
                    ]
                ]
            ],
            'upload' => [
                'type' => Literal::class,
                'options' => [
                    'route' => '/upload',
                    'defaults' => [
                        'controller' => Controller\IndexController::class,
                        'action' => 'upload'
                    ]
                ]
            ]
        ],
    ],
    'controllers' => [
        'factories' => [
            Controller\IndexController::class => InvokableFactory::class,
        ],
    ],
];
