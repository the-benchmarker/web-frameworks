<?php

use CodeIgniter\Router\RouteCollection;

/**
 * @var RouteCollection $routes
 */
$routes->get('', 'Bench::empty');
$routes->get('user/(:segment)', 'Bench::user/$1');
$routes->post('user', 'Bench::empty');
$routes->get('serialization', 'Bench::serialize');
$routes->post('deserialization', 'Bench::deserialize');
$routes->post('upload', 'Bench::upload');
