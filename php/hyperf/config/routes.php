<?php

declare(strict_types=1);

use Hyperf\HttpServer\Router\Router;

Router::addRoute(['GET'], '/', 'App\Controller\IndexController::empty');
Router::addRoute(['GET'], '/user/{id}', 'App\Controller\IndexController::user');
Router::addRoute(['POST'], '/user', 'App\Controller\IndexController::empty');
Router::addRoute(['GET'], '/serialization', 'App\Controller\IndexController::serialize');
Router::addRoute(['POST'], '/deserialization', 'App\Controller\IndexController::deserialize');
Router::addRoute(['POST'], '/upload', 'App\Controller\IndexController::upload');
