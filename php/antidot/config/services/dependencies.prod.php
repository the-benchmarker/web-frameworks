<?php

declare(strict_types=1);

use Antidot\Framework\Application;
use App\Handler\Deserialization;
use App\Handler\Home;
use App\Handler\Serialization;
use App\Handler\Upload;
use App\Handler\User;
use App\Handler\UserId;
use Fidry\CpuCoreCounter\CpuCoreCounter;
use Fidry\CpuCoreCounter\Finder\DummyCpuCoreFinder;
use Fidry\CpuCoreCounter\Finder\FinderRegistry;
use Psr\Container\ContainerInterface;
use Psr\Http\Message\ResponseInterface;
use Psr\Http\Message\ServerRequestInterface;
use React\Http\HttpServer;
use React\Http\Middleware\RequestBodyBufferMiddleware;
use React\Http\Middleware\StreamingRequestMiddleware;
use React\Promise\PromiseInterface;
use function React\Async\async;

$cpuCounter = new CpuCoreCounter([
    ...FinderRegistry::getDefaultLogicalFinders(),
    new DummyCpuCoreFinder(1),  // Fallback value
]);

return [
    'dependencies' => [
        'factories' => [
        HttpServer::class => static function (ContainerInterface $container): HttpServer {
            $application = $container->get(Application::class);
            $server = new HttpServer(
                new StreamingRequestMiddleware(),
                new RequestBodyBufferMiddleware(1024 * 1024),
                static function (ServerRequestInterface $request) use ($application): PromiseInterface {
                    return async(
                        static fn(): ResponseInterface => $application->handle($request)
                    )();
                },
            );
            $server->on('error', static function (): void {
                // Benchmark responses must not write server errors to stdout/stderr.
            });

            return $server;
        },
        ],
    ],
    'services' => [
        Home::class => Home::class,
        User::class => User::class,
        UserId::class => UserId::class,
        Serialization::class => Serialization::class,
        Deserialization::class => Deserialization::class,
        Upload::class => Upload::class,
    ],
    'debug' => false,
    'config_cache_enabled' => true,
    'server' => [
        'host' => "0.0.0.0",
        'port' => 3000,
        'max_concurrency' => 512,
        'buffer_size' => 2048,
        'workers' => $cpuCounter->getCount()
    ]
];
