<?php

require __DIR__ . '/../vendor/autoload.php';

$vega = App\Vega::new();
$http = new Swoole\Http\Server('0.0.0.0', 3000, SWOOLE_BASE, SWOOLE_SOCK_TCP);
$handler = $vega->handler();
$http->on('Request', function ($request, $response) use ($handler) {
    $query = $request->server['query_string'] ?? '';
    if ($query !== '' && strpos($request->server['request_uri'] ?? '', '?') === false) {
        $request->server['request_uri'] .= '?' . $query;
    }
    $handler($request, $response);
});
$http->set([
    'worker_num' => swoole_cpu_num() * 2,
    'enable_coroutine' => false,
    // Swoole consumes a multipart body while parsing it into post/files,
    // which leaves rawContent() empty; /upload reads the raw body.
    'http_parse_post' => false,
    'http_compression' => false,
    'log_file' => '/dev/null',
    'log_level' => SWOOLE_LOG_ERROR,
]);
$http->start();
