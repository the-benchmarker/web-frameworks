<?php

namespace App\Http\Controllers;

use Illuminate\Http\Request;
use Laravel\Lumen\Routing\Controller;
use Symfony\Component\HttpFoundation\File\UploadedFile;

class ApplicationController extends Controller
{
    public function index()
    {
        return '';
    }

    public function serialization(Request $request)
    {
        $parts = explode('&', $request->server->get('QUERY_STRING', ''));
        if (count($parts) !== 1) {
            return response('', 400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return response('', 400);
        }

        return response()->json(array_fill(0, 100, ['seed' => $seed]));
    }

    public function deserialization(Request $request)
    {
        $type = strtolower(trim(explode(';', $request->headers->get('Content-Type', ''), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return response('', 415);
        }
        if ($request->server->get('QUERY_STRING', '') !== '') {
            return response('', 400);
        }
        try {
            $data = json_decode($request->getContent(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return response('', 400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return response('', 400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return response('', 400);
            }
            $checksum += (int) $item->id;
        }

        return response()->json(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function upload(Request $request)
    {
        $contentType = $request->headers->get('Content-Type', '');
        if (strtolower(trim(explode(';', $contentType, 2)[0])) !== 'multipart/form-data') {
            return response('', 415);
        }
        $boundary = null;
        foreach (array_slice(explode(';', $contentType), 1) as $parameter) {
            $pair = explode('=', $parameter, 2);
            if (count($pair) === 2 && strtolower(trim($pair[0])) === 'boundary') {
                $boundary = trim($pair[1]);
                if (strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"')) {
                    $boundary = substr($boundary, 1, -1);
                }
                break;
            }
        }
        // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space.
        if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?-](?:[0-9A-Za-z'()+_,.\/:? -]{0,68}[0-9A-Za-z'()+_,.\/:?-])?\z/", $boundary)) {
            return response('', 400);
        }
        if ($request->server->get('QUERY_STRING', '') !== '') {
            return response('', 400);
        }
        // A text field named "file" cannot supply the file.
        if ($request->request->has('file')) {
            return response('', 400);
        }
        $file = $request->file('file');
        if (is_array($file)) {
            $files = array_values(array_filter($file, fn ($f) => $f instanceof UploadedFile
                && $f->getError() === UPLOAD_ERR_OK && $f->getClientOriginalName() !== ''));
            if (count($files) !== 1) {
                return response('', 400);
            }
            $file = $files[0];
        }
        // Parts with filename="" (UPLOAD_ERR_NO_FILE) are unselected inputs.
        if (!$file instanceof UploadedFile || $file->getError() !== UPLOAD_ERR_OK || $file->getClientOriginalName() === '') {
            return response('', 400);
        }
        $contents = $file->getContent();
        $size = strlen($contents);

        return response()->json([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }
}
