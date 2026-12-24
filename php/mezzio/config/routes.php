<?php

declare(strict_types=1);

use Mezzio\Application;
use Mezzio\MiddlewareFactory;
use Psr\Container\ContainerInterface;

return function (Application $app, MiddlewareFactory $factory, ContainerInterface $container): void {
    $app->route('/', \App\Handler\ContractHandler::class, ['GET']);
    $app->route('/user/{id}', \App\Handler\ContractHandler::class, ['GET']);
    $app->route('/user', \App\Handler\ContractHandler::class, ['POST']);
    $app->route('/serialization', \App\Handler\ContractHandler::class, ['GET']);
    $app->route('/deserialization', \App\Handler\ContractHandler::class, ['POST']);
    $app->route('/upload', \App\Handler\ContractHandler::class, ['POST']);
};
