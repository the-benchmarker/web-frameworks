<?php

require __DIR__ . '/../vendor/autoload.php';
require_once __DIR__ . '/../Contract.php';

use Framework\MVC\App;
use Framework\Routing\RouteCollection;
use Framework\Routing\Router;

(new App([
    'router' => [
        'default' => [
            'callback' => function (Router $router) {
                $router->serve(null, function (RouteCollection $routes) {
                    $routes->get('/', static function () {
                        \Contract::emit('empty');
                        return '';
                    });
                    $routes->get('/user/{segment}', static function ($args) {
                        \Contract::emit('user', (string) $args[0]);
                        return '';
                    });
                    $routes->post('/user', static function () {
                        \Contract::emit('empty');
                        return '';
                    });
                    $routes->get('/serialization', static function () {
                        \Contract::emit('serialize');
                        return '';
                    });
                    $routes->post('/deserialization', static function () {
                        \Contract::emit('deserialize');
                        return '';
                    });
                    $routes->post('/upload', static function () {
                        \Contract::emit('upload');
                        return '';
                    });
                });
            },
        ],
    ],
]))->runHttp();
