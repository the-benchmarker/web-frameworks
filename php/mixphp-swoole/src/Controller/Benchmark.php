<?php

namespace App\Controller;

use Mix\Vega\Context;

class Benchmark
{
    /**
     * @param Context $ctx
     */
    public function index(Context $ctx)
    {
        $ctx->string(200, '');
    }

    /**
     * @param Context $ctx
     */
    public function get(Context $ctx)
    {
        $path = $ctx->request->server['path_info'] ?? '/';
        $id = rawurldecode(substr($path, strlen('/user/')));
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            $ctx->string(400, '');
            return;
        }
        $ctx->JSON(200, ['id' => $id]);
    }

    /**
     * @param Context $ctx
     */
    public function create(Context $ctx)
    {
        $ctx->string(200, '');
    }

    /**
     * @param Context $ctx
     */
    public function serialization(Context $ctx)
    {
        $uri = $ctx->request->server['request_uri'] ?? '/';
        $query = explode('?', $uri, 2)[1] ?? '';
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            $ctx->string(400, '');
            return;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            $ctx->string(400, '');
            return;
        }
        $ctx->JSON(200, array_fill(0, 100, ['seed' => $seed]));
    }

    /**
     * @param Context $ctx
     */
    public function deserialization(Context $ctx)
    {
        $request = $ctx->request;
        $type = strtolower(trim(explode(';', $request->header['content-type'] ?? '', 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            $ctx->string(415, '');
            return;
        }
        $uri = $request->server['request_uri'] ?? '/';
        if (strpos($uri, '?') !== false) {
            $ctx->string(400, '');
            return;
        }
        $body = $request->rawContent();
        if ($body === false) {
            $ctx->string(400, '');
            return;
        }
        try {
            $data = json_decode($body, false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $e) {
            $ctx->string(400, '');
            return;
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            $ctx->string(400, '');
            return;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                $ctx->string(400, '');
                return;
            }
            $checksum += (int) $item->id;
        }
        $ctx->JSON(200, ['count' => count($data->items), 'checksum' => $checksum]);
    }

    /**
     * @param Context $ctx
     */
    public function upload(Context $ctx)
    {
        $request = $ctx->request;
        $contentType = $request->header['content-type'] ?? '';
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            $ctx->string(415, '');
            return;
        }
        $boundary = null;
        if (preg_match('/;\s*boundary\s*=\s*"([^"]*)"/i', $contentType, $matches)) {
            $boundary = $matches[1];
        } elseif (preg_match('/;\s*boundary\s*=\s*([^;\s]+)/i', $contentType, $matches)) {
            $boundary = $matches[1];
        }
        if ($boundary === null || $boundary === '') {
            $ctx->string(400, '');
            return;
        }
        $uri = $request->server['request_uri'] ?? '/';
        if (strpos($uri, '?') !== false) {
            $ctx->string(400, '');
            return;
        }
        $files = $request->files ?? [];
        $file = $files['file'] ?? null;
        $post = $request->post ?? [];
        if (!is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK
            || ($file['name'] ?? '') === '' || array_key_exists('file', $post)) {
            $ctx->string(400, '');
            return;
        }
        $contents = file_get_contents($file['tmp_name']);
        if ($contents === false) {
            $ctx->string(400, '');
            return;
        }
        $ctx->JSON(200, [
            'first_byte' => $contents === '' ? null : ord($contents[0]),
            'last_byte' => $contents === '' ? null : ord($contents[strlen($contents) - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }

}
