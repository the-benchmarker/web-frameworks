<?php

$router->get('/', [
    'uses' => 'ApplicationController@index',
]);

$router->get('/user/{id}', [
    'uses' => 'UserController@show',
]);

$router->post('/user', [
    'uses' => 'UserController@create',
]);

$router->get('/serialization', [
    'uses' => 'ApplicationController@serialization',
]);

$router->post('/deserialization', [
    'uses' => 'ApplicationController@deserialization',
]);

$router->post('/upload', [
    'uses' => 'ApplicationController@upload',
]);
