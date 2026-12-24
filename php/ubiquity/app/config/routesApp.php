<?php

use Ubiquity\controllers\Router;

require_once dirname(__DIR__, 2) . '/Contract.php';

Router::get('_default', static function () {
    \Contract::emit('empty');
});

Router::get('/user/{id}', static function ($id) {
    \Contract::emit('user', rawurldecode($id));
});

Router::post('/user', static function () {
    \Contract::emit('empty');
});

Router::get('/serialization', static function () {
    \Contract::emit('serialize');
});

Router::post('/deserialization', static function () {
    \Contract::emit('deserialize');
});

Router::post('/upload', static function () {
    \Contract::emit('upload');
});

Router::addCallableRoute('{page}', function ($page) { http_response_code(404); });
