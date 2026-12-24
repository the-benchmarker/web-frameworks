<?php

require __DIR__ . '/../vendor/autoload.php';
require_once __DIR__ . '/../Contract.php';

$f3 = Base::instance();

$f3->route('GET /', function ($f3) {
    Contract::emit('empty');
});

$f3->route('GET /user/@id', function ($f3) {
    Contract::emit('user', rawurldecode($f3->get('PARAMS.id')));
});

$f3->route('POST /user', function ($f3) {
    Contract::emit('empty');
});

$f3->route('GET /serialization', function ($f3) {
    Contract::emit('serialize');
});

$f3->route('POST /deserialization', function ($f3) {
    Contract::emit('deserialize');
});

$f3->route('POST /upload', function ($f3) {
    Contract::emit('upload');
});

$f3->run();
