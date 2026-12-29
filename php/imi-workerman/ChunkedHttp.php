<?php

declare(strict_types=1);

// Load the protocol adapter only after IMI has initialized Composer and its app path.
spl_autoload_register(static function (string $class): void {
    if ($class === 'Protocols\Http') {
        require __DIR__ . '/ChunkedHttpAdapter.php';
    }
});
