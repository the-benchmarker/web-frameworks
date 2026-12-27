<?php

use Swoole\Http\Request;
use Swoole\Http\Response;
use Swoole\Http\Server;

include __DIR__ . "/../vendor/autoload.php";

$http = new Server('0.0.0.0', 3000, SWOOLE_BASE, SWOOLE_SOCK_TCP);
$http->set([
    'worker_num' => swoole_cpu_num() * 2,
    'enable_coroutine' => false,
    // Swoole consumes a multipart body while parsing it into post/files,
    // which leaves the raw body empty; /upload reads the raw body.
    'http_parse_post' => false,
    'http_compression' => false,
    'log_file' => '/dev/null',
    'log_level' => SWOOLE_LOG_ERROR,
]);

$config = [
    'common' => [
        'debug' => false,
        'allowed.hosts' => null,
        'log.enabled' => false,
        'max.log.level' => 'info',
        'max.cli.log.level' => 'info',
        'routes.auto-update' => true,
        'container.mock.allowed' => false,
        'app.cache.on' => false,
        'show.request.id' => false,
    ],
    'main' => [
        'session.enabled' => false,
    ],
    'system' => [
        'classes.autoload' => true,
        'classes.preload' => true,
        'events.used' => false,
        'async.clear.state' => false,
    ],
];

$app = new Hleb\HlebAsyncBootstrap(__DIR__, $config);

$http->on('request', function ($request, Response $response) use ($app) {
    if (!empty($request->server['query_string']) && !str_contains($request->server['request_uri'], '?')) {
        $request->server['request_uri'] .= '?' . $request->server['query_string'];
    }
    $result = $app->load($request)->getResponse();
    foreach ($result->getHeaders() as $name => $header) {
        $response->header($name, $header);
    }
    $response->status($result->getStatus(), (string)$result->getReason());
    $response->end($result->getBody());
});

$http->start();
