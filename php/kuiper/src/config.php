<?php

declare(strict_types=1);

return [
    'application' => [
        'web' => [
            'log_sample_rate' => 0,
            'log_file' => '/dev/null',
            'access_log_enabled' => false,
            'error' => [
                'display' => false,
                'logging' => false,
            ],
        ],
    ],
];
