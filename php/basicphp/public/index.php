<?php

require_once __DIR__ . '/../Basic.php';
require_once __DIR__ . '/../Contract.php';

Basic::route('GET', '/', function () {
    Contract::emit('empty');
});
Basic::route('GET', '/user/(:any)', function () {
    Contract::emit('user', rawurldecode((string) Basic::segment(2)));
});
Basic::route('POST', '/user', function () {
    Contract::emit('empty');
});
Basic::route('GET', '/serialization', function () {
    Contract::emit('serialize');
});
Basic::route('POST', '/deserialization', function () {
    Contract::emit('deserialize');
});
Basic::route('POST', '/upload', function () {
    Contract::emit('upload');
});

Basic::apiResponse(404);
