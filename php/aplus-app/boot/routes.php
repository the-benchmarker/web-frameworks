<?php

use Framework\Routing\RouteCollection;

App::router()->serve(null, static function (RouteCollection $routes): void {
    $routes->get('/', 'App\Controllers\Benchmark::empty', 'route0');
    $routes->get('/user/{segment}', 'App\Controllers\Benchmark::user/$0', 'route1');
    $routes->post('/user', 'App\Controllers\Benchmark::empty', 'route2');
    $routes->get('/serialization', 'App\Controllers\Benchmark::serialize', 'route3');
    $routes->post('/deserialization', 'App\Controllers\Benchmark::deserialize', 'route4');
    $routes->post('/upload', 'App\Controllers\Benchmark::upload', 'route5');
});
