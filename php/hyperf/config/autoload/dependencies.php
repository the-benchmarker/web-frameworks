<?php

declare(strict_types=1);

use Hyperf\HttpMessage\Server\RequestParserInterface;

return [
    // The benchmark controllers validate raw bodies themselves. Hyperf's default
    // parser would reject malformed JSON before the controller can return 400.
    RequestParserInterface::class => static fn (): RequestParserInterface => new class implements RequestParserInterface {
        public function parse(string $rawBody, string $contentType): array
        {
            return [];
        }

        public function has(string $contentType): bool
        {
            return false;
        }
    },
];
