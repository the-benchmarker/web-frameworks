<?php

declare(strict_types=1);

use kuiper\runtime\MappedRequestHandler;
use Psr\Container\ContainerInterface;

require_once dirname(__DIR__).'/vendor/autoload_runtime.php';

return static function (ContainerInterface $container): MappedRequestHandler {
    return $container->get(MappedRequestHandler::class);
};
