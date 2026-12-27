<?php

declare(strict_types=1);

use Workerman\Connection\TcpConnection;

/**
 * Workerman rejects chunked request bodies before the application sees them.
 * Normalize chunked framing into a normal HTTP buffer before decoding.
 */
final class MixChunkedHttp extends \Workerman\Protocols\Http
{
    public static function input(string $buffer, TcpConnection $connection): int
    {
        $headerEnd = strpos($buffer, "\r\n\r\n");
        if ($headerEnd !== false) {
            $header = substr($buffer, 0, $headerEnd);
            if (preg_match('/^Transfer-Encoding\s*:/im', $header)) {
                if (!preg_match('/^Transfer-Encoding\s*:\s*chunked\s*$/im', $header)
                    || preg_match('/^Content-Length\s*:/im', $header)) {
                    $connection->close("HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n", true);

                    return 0;
                }
                $connection->context ??= new \stdClass();
                $connection->context->chunked = true;

                return self::inputChunked($buffer, $connection, $headerEnd + 4);
            }
        }

        return parent::input($buffer, $connection);
    }

    public static function decode(string $buffer, TcpConnection $connection): mixed
    {
        if (!empty($connection->context->chunked)) {
            unset($connection->context->chunked);
            $buffer = self::decodeChunked($buffer);
        }

        return parent::decode($buffer, $connection);
    }

    private static function inputChunked(string $buffer, TcpConnection $connection, int $headerLength): int
    {
        $pos = $headerLength;
        $bufferLength = strlen($buffer);
        $maxSize = $connection->maxPackageSize;

        while (true) {
            $lineEnd = strpos($buffer, "\r\n", $pos);
            if ($lineEnd === false) {
                return 0;
            }

            $semicolon = strpos($buffer, ';', $pos);
            $hexEnd = $semicolon !== false && $semicolon < $lineEnd ? $semicolon : $lineEnd;
            $hex = substr($buffer, $pos, $hexEnd - $pos);
            if ($hex === '' || !ctype_xdigit($hex) || isset($hex[16])) {
                $connection->close("HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n", true);

                return 0;
            }
            $chunkSize = hexdec($hex);
            if (is_float($chunkSize)) {
                $connection->close("HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n", true);

                return 0;
            }
            $pos = $lineEnd + 2;

            if ($chunkSize === 0) {
                while (true) {
                    $lineEnd = strpos($buffer, "\r\n", $pos);
                    if ($lineEnd === false) {
                        return 0;
                    }
                    if ($lineEnd === $pos) {
                        $length = $pos + 2;
                        if ($length > $maxSize) {
                            $connection->close("HTTP/1.1 413 Payload Too Large\r\n\r\n", true);

                            return 0;
                        }

                        return $length;
                    }
                    $pos = $lineEnd + 2;
                }
            }

            if ($pos + $chunkSize + 2 > $bufferLength) {
                return 0;
            }
            if (substr($buffer, $pos + $chunkSize, 2) !== "\r\n") {
                $connection->close("HTTP/1.1 400 Bad Request\r\nContent-Length: 0\r\n\r\n", true);

                return 0;
            }
            $pos += $chunkSize + 2;
            if ($pos > $maxSize) {
                $connection->close("HTTP/1.1 413 Payload Too Large\r\n\r\n", true);

                return 0;
            }
        }
    }

    private static function decodeChunked(string $buffer): string
    {
        $headerEnd = strpos($buffer, "\r\n\r\n");
        $header = preg_replace('~\r\nTransfer-Encoding[ \t]*:[^\r]*~i', '', substr($buffer, 0, $headerEnd), 1);
        $body = '';
        $pos = $headerEnd + 4;
        $bufferLength = strlen($buffer);

        while (true) {
            $lineEnd = strpos($buffer, "\r\n", $pos);
            if ($lineEnd === false) {
                break;
            }
            $semicolon = strpos($buffer, ';', $pos);
            $hexEnd = $semicolon !== false && $semicolon < $lineEnd ? $semicolon : $lineEnd;
            $hex = substr($buffer, $pos, $hexEnd - $pos);
            if ($hex === '' || !ctype_xdigit($hex) || isset($hex[16])) {
                break;
            }
            $chunkSize = hexdec($hex);
            if (is_float($chunkSize)) {
                break;
            }
            $pos = $lineEnd + 2;

            if ($chunkSize === 0) {
                break;
            }
            if ($pos + $chunkSize + 2 > $bufferLength || substr($buffer, $pos + $chunkSize, 2) !== "\r\n") {
                break;
            }
            $body .= substr($buffer, $pos, $chunkSize);
            $pos += $chunkSize + 2;
        }

        return $header . "\r\nContent-Length: " . strlen($body) . "\r\n\r\n" . $body;
    }
}

class_alias(MixChunkedHttp::class, 'Protocols\Http');
