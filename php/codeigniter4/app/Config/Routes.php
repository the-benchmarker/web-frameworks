<?php

use CodeIgniter\Router\RouteCollection;

/**
 * @var RouteCollection $routes
 */
$routes->get('/', 'Home::index');
$routes->get('user/(:segment)', 'User::view/$1');
$routes->post('user', 'User::list');
$routes->get('serialization', 'Home::serialization');
$routes->post('deserialization', 'Home::deserialization');
$routes->post('upload', 'Home::upload');
