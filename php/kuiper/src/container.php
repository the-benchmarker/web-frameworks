<?php

declare(strict_types=1);

use app\config\BenchmarkConfiguration;

return [
    'configuration' => [
        BenchmarkConfiguration::class,
    ],
    'component_scan' => [
        'app'
    ],
];
