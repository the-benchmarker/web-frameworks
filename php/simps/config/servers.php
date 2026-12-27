<?php

declare(strict_types=1);
/**
 * This file is part of Simps.
 *
 * @link     https://simps.io
 * @document https://doc.simps.io
 * @license  https://github.com/simple-swoole/simps/blob/master/LICENSE
 */

return [
    'mode' => SWOOLE_BASE,
    'http' => [
        'ip' => '0.0.0.0',
        'port' => 3000,
        'sock_type' => SWOOLE_SOCK_TCP,
        'callbacks' => [
        ],
        'settings' => [
            'worker_num' => swoole_cpu_num() * 2,
            'enable_coroutine' => false,
            // Swoole consumes a multipart body while parsing it into post/files,
            // which leaves rawContent() empty; /upload reads the raw body.
            'http_parse_post' => false,
            'http_compression' => false,
            'log_file' => '/dev/null',
            'log_level' => SWOOLE_LOG_ERROR,
        ],
    ],
];
