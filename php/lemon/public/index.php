<?php

use Lemon\Kernel\Application;
use Lemon\Protection\Middlwares\Csrf;
use Lemon\Route;

require __DIR__ . '/../vendor/autoload.php';
require_once __DIR__ . '/../Contract.php';
Application::init(__DIR__);

Route::get('/', static function () {
    \Contract::emit('empty');
    return '';
});

Route::get('/user/{id}', static function ($id) {
    \Contract::emit('user', rawurldecode($id));
    return '';
});

Route::post('/user', static function () {
    \Contract::emit('empty');
    return '';
})->exclude(Csrf::class);

Route::get('/serialization', static function () {
    \Contract::emit('serialize');
    return '';
});

Route::post('/deserialization', static function () {
    \Contract::emit('deserialize');
    return '';
})->exclude(Csrf::class);

Route::post('/upload', static function () {
    \Contract::emit('upload');
    return '';
})->exclude(Csrf::class);

