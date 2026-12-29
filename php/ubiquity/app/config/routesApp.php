<?php

use Ubiquity\controllers\Router;

/**
 * **************************
 * Ubiquity micro application
 * **************************
 */

Router::get('_default', function (): void {
    echo '';
});

Router::get('/user/{id}', function ($id): void {
    echo $id;
});

Router::post('/user', function (): void {
    echo '';
});

Router::addCallableRoute('{page}', function ($page): void {
    \http_response_code(404);
});
