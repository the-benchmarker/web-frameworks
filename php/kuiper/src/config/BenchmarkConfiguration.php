<?php

declare(strict_types=1);

namespace app\config;

use kuiper\di\attribute\Bean;
use kuiper\di\attribute\Configuration;
use kuiper\runtime\SwooleServerExtension;

#[Configuration]
class BenchmarkConfiguration
{
    #[Bean]
    public function swooleServerExtension(): SwooleServerExtension
    {
        return new class implements SwooleServerExtension {
            public function getServerSettings(): array
            {
                return [
                    'http_parse_post' => false,
                    'http_compression' => false,
                    'log_file' => '/dev/null',
                    'log_level' => SWOOLE_LOG_ERROR,
                ];
            }

            public function configure(object $server, \Closure $containerAccessor): void
            {
            }

            public function onWorkerStart(object $server, int $workerId, bool $taskWorker): void
            {
            }
        };
    }
}
