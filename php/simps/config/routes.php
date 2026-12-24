<?php

return [
    ['GET', '/', '\App\Controller\IndexController@empty'],
    ['GET', '/user/{id}', '\App\Controller\IndexController@user'],
    ['POST', '/user', '\App\Controller\IndexController@empty'],
    ['GET', '/serialization', '\App\Controller\IndexController@serialize'],
    ['POST', '/deserialization', '\App\Controller\IndexController@deserialize'],
    ['POST', '/upload', '\App\Controller\IndexController@upload'],
];
