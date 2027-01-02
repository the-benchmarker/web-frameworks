<?php
require_once __DIR__ . '/vendor/autoload.php';


use Adapterman\Adapterman;
use Workerman\Worker;

Adapterman::init();

$http_worker                = new Worker('http://0.0.0.0:3000');
$http_worker->count         = (int) shell_exec('nproc');
$http_worker->reusePort     = true;
$http_worker->name          = 'AdapterMan-Symfony';

$http_worker->onWorkerStart = static function (): void {
    
    require __DIR__.'/start.php';
};

$http_worker->onMessage = static function ($connection, $request): void {

    $connection->send(run());
};

Worker::$logFile = '/dev/null';
Worker::runAll();
