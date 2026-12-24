<?php

require_once __DIR__ . '/vendor/autoload.php';
require_once __DIR__ . '/Contract.php';

use Workerman\Worker;

$worker = new Worker('http://0.0.0.0:3000');
$worker->count = shell_exec('nproc') ?: 32;
$worker->reusePort = true;
$worker->onMessage = static function ($connection, $request) {
    [$route, $id] = Contract::route($request->method(), $request->path());
    [$status, $headers, $body] = Contract::handle(
        $route, $id, $request->queryString(), $request->header('content-type', ''),
        fn () => $request->rawBody(),
        fn () => Contract::uploaded($request->file('file'))
    );
    $connection->send(new \Workerman\Protocols\Http\Response($status, $headers, $body));
};
Worker::$logFile = '/dev/null';
Worker::runAll();
