<?php

declare(strict_types=1);

final class Contract
{
    private static function json(mixed $value): array
    {
        return [200, ['Content-Type' => 'application/json'], json_encode($value, JSON_THROW_ON_ERROR)];
    }

    private static function media(string $contentType): string
    {
        return strtolower(trim(explode(';', $contentType, 2)[0]));
    }

    private static function boundary(string $contentType): bool
    {
        if (!preg_match('~(?:^|;)\s*boundary\s*=\s*(?:"([^"]*)"|([^;\s]+))~i', $contentType, $match)) {
            return false;
        }
        $boundary = $match[1] !== '' ? $match[1] : ($match[2] ?? '');
        return strlen($boundary) >= 1 && strlen($boundary) <= 70 && !str_ends_with($boundary, ' ')
            && preg_match("~^[0-9A-Za-z'()+_,./:=? -]+$~D", $boundary) === 1;
    }

    private static function hashFile($stream): array
    {
        $hash = hash_init('sha256');
        $first = $last = null;
        while (true) {
            if (is_resource($stream)) {
                if (feof($stream)) break;
                $chunk = fread($stream, 65536);
            } else {
                if ($stream->eof()) break;
                $chunk = $stream->read(65536);
            }
            if ($chunk === false || $chunk === '') {
                if (is_resource($stream) ? feof($stream) : $stream->eof()) break;
                throw new RuntimeException('Unable to read uploaded file');
            }
            $first ??= ord($chunk[0]);
            $last = ord($chunk[strlen($chunk) - 1]);
            hash_update($hash, $chunk);
        }
        return self::json(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }

    public static function handle(string $route, ?string $id, string $query, string $ct, callable $body, callable $file): array
    {
        $bad = [400, [], ''];
        $unsupported = [415, [], ''];
        try {
            switch ($route) {
                case 'empty':
                    return [200, [], ''];
                case 'user':
                    return $id !== null && preg_match('/^[0-9]{8}$/D', $id)
                        ? self::json(['id' => $id]) : $bad;
                case 'serialize':
                    $pairs = explode('&', $query);
                    if (count($pairs) !== 1) return $bad;
                    $pair = explode('=', $pairs[0], 2);
                    if (count($pair) !== 2 || urldecode($pair[0]) !== 'seed') return $bad;
                    $seed = urldecode($pair[1]);
                    if (!preg_match('/^[a-z]{8}$/D', $seed)) return $bad;
                    return self::json(array_fill(0, 100, ['seed' => $seed]));
                case 'deserialize':
                    $media = self::media($ct);
                    if (!in_array($media, ['application/json', 'text/x-json', 'application/jsonrequest'], true)
                        && !(str_contains($media, '/') && str_ends_with($media, '+json'))) return $unsupported;
                    if ($query !== '') return $bad;
                    $data = json_decode($body(), false, 512, JSON_THROW_ON_ERROR);
                    if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) return $bad;
                    $sum = 0;
                    foreach ($data->items as $item) {
                        $n = is_object($item) ? ($item->id ?? null) : null;
                        if ((!is_int($n) && !is_float($n)) || !is_finite((float) $n)
                            || $n < 0 || $n > 1000000 || floor($n) != $n) return $bad;
                        $sum += (int) $n;
                    }
                    return self::json(['count' => 100, 'checksum' => $sum]);
                case 'upload':
                    if (self::media($ct) !== 'multipart/form-data') return $unsupported;
                    if (!self::boundary($ct)) return $bad;
                    $stream = $file();
                    return $stream === null ? $bad : self::hashFile($stream);
                default:
                    return [404, [], ''];
            }
        } catch (Throwable $e) {
            return $bad;
        }
    }

    public static function psr($request, $response, string $route, ?string $id = null)
    {
        [$status, $headers, $body] = self::handle(
            $route, $id, $request->getUri()->getQuery(), $request->getHeaderLine('Content-Type'),
            fn () => (string) $request->getBody(),
            function () use ($request) {
                $files = $request->getUploadedFiles();
                $file = $files['file'] ?? null;
                if (!$file instanceof \Psr\Http\Message\UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
                    || $file->getClientFilename() === '') return null;
                return $file->getStream();
            }
        );
        $response = $response->withStatus($status);
        foreach ($headers as $key => $value) $response = $response->withHeader($key, $value);
        if ($body !== '') $response->getBody()->write($body);
        return $response;
    }

    public static function foundation($request, string $route, ?string $id = null)
    {
        [$status, $headers, $body] = self::handle(
            $route, $id, (string) $request->server->get('QUERY_STRING', ''), (string) $request->headers->get('Content-Type', ''),
            fn () => $request->getContent(),
            function () use ($request) {
                $file = $request->files->get('file');
                if (!$file instanceof \Symfony\Component\HttpFoundation\File\UploadedFile
                    || !$file->isValid() || $file->getClientOriginalName() === '') return null;
                $stream = fopen($file->getPathname(), 'rb');
                return $stream === false ? null : $stream;
            }
        );
        return new \Symfony\Component\HttpFoundation\Response($body, $status, $headers);
    }

    public static function emit(string $route, ?string $id = null): void
    {
        [$status, $headers, $body] = self::handle(
            $route, $id, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
            fn () => file_get_contents('php://input'),
            function () {
                $file = $_FILES['file'] ?? null;
                if (!is_array($file) || ($file['error'] ?? null) !== UPLOAD_ERR_OK
                    || !is_string($file['name'] ?? null) || $file['name'] === '') return null;
                $stream = fopen($file['tmp_name'], 'rb');
                return $stream === false ? null : $stream;
            }
        );
        http_response_code($status);
        foreach ($headers as $key => $value) header("$key: $value");
        echo $body;
    }

    public static function uploaded($file)
    {
        if (!is_array($file) || ($file['error'] ?? null) !== UPLOAD_ERR_OK
            || !is_string($file['name'] ?? null) || $file['name'] === '') return null;
        $stream = fopen($file['tmp_name'], 'rb');
        return $stream === false ? null : $stream;
    }

    public static function route(string $method, string $path): array
    {
        if ($method === 'GET' && $path === '/') return ['empty', null];
        if ($method === 'POST' && $path === '/user') return ['empty', null];
        if ($method === 'GET' && $path === '/serialization') return ['serialize', null];
        if ($method === 'POST' && $path === '/deserialization') return ['deserialize', null];
        if ($method === 'POST' && $path === '/upload') return ['upload', null];
        if ($method === 'GET' && preg_match('~^/user/([^/]+)$~D', $path, $match))
            return ['user', rawurldecode($match[1])];
        return ['missing', null];
    }

    public static function swoole($request, $response): void
    {
        [$route, $id] = self::route($request->server['request_method'] ?? '', $request->server['request_uri'] ?? '');
        [$status, $headers, $body] = self::handle(
            $route, $id, $request->server['query_string'] ?? '', $request->header['content-type'] ?? '',
            fn () => $request->rawContent() ?: '',
            fn () => self::uploaded($request->files['file'] ?? null)
        );
        $response->status($status);
        foreach ($headers as $key => $value) $response->header($key, $value);
        $response->end($body);
    }

    public static function globals(string $route, ?string $id = null): array
    {
        return self::handle($route, $id, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
            fn () => file_get_contents('php://input'), fn () => self::uploaded($_FILES['file'] ?? null));
    }

    public static function bytes(string $bytes)
    {
        $stream = fopen('php://temp', 'w+b');
        if ($stream === false) throw new RuntimeException('Unable to open temporary stream');
        fwrite($stream, $bytes);
        rewind($stream);
        return $stream;
    }

    public static function psrResult($request, string $route, ?string $id = null): array
    {
        return self::handle($route, $id, $request->getUri()->getQuery(), $request->getHeaderLine('Content-Type'),
            fn () => (string) $request->getBody(),
            function () use ($request) {
                $file = $request->getUploadedFiles()['file'] ?? null;
                if (!$file instanceof \Psr\Http\Message\UploadedFileInterface || $file->getError() !== UPLOAD_ERR_OK
                    || $file->getClientFilename() === '') return null;
                return $file->getStream();
            });
    }
}
