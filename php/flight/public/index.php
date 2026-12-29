<?php

require '../vendor/autoload.php';

Flight::route(
    'GET /',
    function (): void {
        echo '';
    }
);

Flight::route(
    'GET /user/@id',
    function ($id): void {
        echo $id;
    }
);

Flight::route(
    'POST /user',
    function (): void {
        echo '';
    }
);

Flight::start();
