<?php

/**
 * 路由设置
 */

use One\Http\Router;

Router::get('/', \App\Controllers\IndexController::class . '@index');

Router::get('/user/{id}', \App\Controllers\IndexController::class . '@get');

Router::post('/user', \App\Controllers\IndexController::class . '@create');

Router::get('/serialization', \App\Controllers\IndexController::class . '@serialization');

Router::post('/deserialization', \App\Controllers\IndexController::class . '@deserialization');

Router::post('/upload', \App\Controllers\IndexController::class . '@upload');
