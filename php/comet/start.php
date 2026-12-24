<?php

require_once __DIR__ . '/vendor/autoload.php';

! defined('WORKERS_COUNT') && define('WORKERS_COUNT', shell_exec('nproc'));

require_once __DIR__ . '/Contract.php';

use Comet\Comet;

Workerman\Worker::$logFile = '/dev/null';

$app = new Comet([
    'port'    => 3000,
    'workers' => intval(WORKERS_COUNT),
]);


$app->get('/', static fn ($request, $response, $args = []) => \Contract::psr($request, $response, 'empty'));
$app->get('/user/{id}', static fn ($request, $response, $args = []) => \Contract::psr($request, $response, 'user', $args['id'] ?? null));
$app->post('/user', static fn ($request, $response, $args = []) => \Contract::psr($request, $response, 'empty'));
$app->get('/serialization', static fn ($request, $response, $args = []) => \Contract::psr($request, $response, 'serialize'));
$app->post('/deserialization', static fn ($request, $response, $args = []) => \Contract::psr($request, $response, 'deserialize'));
$app->post('/upload', static fn ($request, $response, $args = []) => \Contract::psr($request, $response, 'upload'));

$app->run();
