<?php

declare(strict_types=1);

use Antidot\Framework\Application;
use Psr\Container\ContainerInterface;

return static function (Application $app, ContainerInterface $container): void {
    $app->get('/', [\App\Handler\ContractHandler::class], 'get__');
    $app->get('/user/{id}', [\App\Handler\ContractHandler::class], 'get__user_id');
    $app->post('/user', [\App\Handler\ContractHandler::class], 'post__user');
    $app->get('/serialization', [\App\Handler\ContractHandler::class], 'get__serialization');
    $app->post('/deserialization', [\App\Handler\ContractHandler::class], 'post__deserialization');
    $app->post('/upload', [\App\Handler\ContractHandler::class], 'post__upload');
};
