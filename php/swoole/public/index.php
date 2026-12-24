<?php

require_once __DIR__ . '/../Contract.php';

use Swoole\Http\Server;
use Swoole\Http\Request;
use Swoole\Http\Response;

$server = new Server('0.0.0.0', 3000, SWOOLE_BASE);
$server->set([
    'log_file' => '/dev/null',
    'log_level' => SWOOLE_LOG_ERROR,
    'worker_num'        => swoole_cpu_num(),
    'enable_reuse_port' => true,
    'http_compression'  => false,
    'enable_coroutine'  => false,
]);
$server->on('request', static fn ($request, $response) => Contract::swoole($request, $response));

$server->start();
