<?php

namespace App\Bootstrap;

use Hleb\HlebAsyncBootstrap;
use Hleb\Init\Headers\ParseSwooleHeaders;

final class AsyncBootstrap extends HlebAsyncBootstrap
{
    #[\Override]
    protected function parseWorkermanRequest(object $req): array
    {
        [$body, $headers] = parent::parseWorkermanRequest($req);
        $headers = $this->parseHeaders($headers, ParseSwooleHeaders::class);

        // The parent builds the request URI from the full URI (with query string)
        // and the query string rebuilt from parsed parameters, which breaks route
        // matching and loses repeated or percent-encoded parameter names.
        // Use the raw path and query string of the original request instead;
        // standardization() will derive the document URI and query string from it.
        $_SERVER['REQUEST_URI'] = $req->path()
            . ($req->queryString() !== '' ? '?' . $req->queryString() : '');

        return [$body, $headers];
    }
}
