<?php

require '../vendor/autoload.php';

$f3 = Base::instance();

$f3->route(
    'GET /',
    function (): void {
        echo '';
    }
);

$f3->route(
    'GET /user/@id',
    function ($f3): void {
        echo $f3->get('PARAMS.id');
    }
);

$f3->route(
    'POST /user',
    function (): void {
        echo '';
    }
);

$f3->run();
