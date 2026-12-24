<?php

namespace App\Controller;

use Symfony\Component\HttpFoundation\File\UploadedFile;
use Symfony\Component\HttpFoundation\JsonResponse;
use Symfony\Component\HttpFoundation\Request;
use Symfony\Component\HttpFoundation\Response;

class ApplicationController
{
    public function ping(): Response
    {
        return new Response('');
    }

    public function user(string $id): Response
    {
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            return new Response('', 400);
        }

        return new JsonResponse(['id' => $id]);
    }

    public function create(): Response
    {
        return new Response('');
    }

    public function serialization(Request $request): Response
    {
        $parts = explode('&', $request->server->get('QUERY_STRING', ''));
        if (count($parts) !== 1) {
            return new Response('', 400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return new Response('', 400);
        }

        return new JsonResponse(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserialization(Request $request): Response
    {
        $type = strtolower(trim(explode(';', $request->headers->get('Content-Type', ''), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return new Response('', 415);
        }
        if ($request->server->get('QUERY_STRING', '') !== '') {
            return new Response('', 400);
        }
        try {
            $data = json_decode($request->getContent(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return new Response('', 400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return new Response('', 400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return new Response('', 400);
            }
            $checksum += (int) $item->id;
        }

        return new JsonResponse(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function upload(Request $request): Response
    {
        $type = strtolower(trim(explode(';', $request->headers->get('Content-Type', ''), 2)[0]));
        if ($type !== 'multipart/form-data') {
            return new Response('', 415);
        }
        if ($request->server->get('QUERY_STRING', '') !== '') {
            return new Response('', 400);
        }
        $file = $request->files->get('file');
        if (!$file instanceof UploadedFile || !$file->isValid() || $file->getClientOriginalName() === '') {
            return new Response('', 400);
        }
        $stream = $file->openFile('rb');
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        while (!$stream->eof()) {
            $chunk = $stream->fread(65536);
            if ($chunk !== '') {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }

        return new JsonResponse(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }
}
