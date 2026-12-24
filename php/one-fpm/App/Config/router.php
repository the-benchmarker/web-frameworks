<?php

use One\Http\Router;
use App\Controllers\IndexController;

Router::get('/', IndexController::class . '@empty');
Router::get('/user/{id}', IndexController::class . '@user');
Router::post('/user', IndexController::class . '@empty');
Router::get('/serialization', IndexController::class . '@serialize');
Router::post('/deserialization', IndexController::class . '@deserialize');
Router::post('/upload', IndexController::class . '@upload');
