<?php
use Framework\Routing\RouteCollection;

App::router()->serve(null, static function (RouteCollection $routes) : void {
    $routes->namespace('App\Controllers', [
        $routes->get('/', 'Home::index', 'home'),
        $routes->get('/user/{segment}', 'User::show/$0', 'user.show'),
        $routes->post('/user', 'User::create', 'user.create'),
        $routes->get('/serialization', 'Serialization::index', 'serialization'),
        $routes->post('/deserialization', 'Deserialization::create', 'deserialization'),
        $routes->post('/upload', 'Upload::create', 'upload'),
    ]);
});
