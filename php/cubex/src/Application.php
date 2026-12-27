<?php

namespace App;

use Cubex\Controller\Controller;
use Packaged\Http\Response;
use Packaged\Http\Responses\JsonResponse;
use Symfony\Component\HttpFoundation\File\UploadedFile;

class Application extends Controller
{
    protected function _generateRoutes()
    {
        yield self::_route('/user/{id}', 'user');
        yield self::_route('/user', 'user');
        yield self::_route('/serialization', 'serialization');
        yield self::_route('/deserialization', 'deserialization');
        yield self::_route('/upload', 'upload');
        yield self::_route('/', 'home');
    }

    public function getHome()
    {
        return "";
    }

    public function postUser()
    {
        return "";
    }

    public function getUser()
    {
        $id = $this->routeData()->get('id');
        if(!is_string($id))
        {
            return Response::create('', 400);
        }
        $id = rawurldecode($id);
        if(!preg_match('/\A[0-9]{8}\z/D', $id))
        {
            return Response::create('', 400);
        }

        return JsonResponse::create(['id' => $id]);
    }

    public function getSerialization()
    {
        $parts = explode('&', $this->request()->server->get('QUERY_STRING', ''));
        if(count($parts) !== 1)
        {
            return Response::create('', 400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed))
        {
            return Response::create('', 400);
        }

        return JsonResponse::create(array_fill(0, 100, ['seed' => $seed]));
    }

    public function postDeserialization()
    {
        $request = $this->request();
        $type = strtolower(trim(explode(';', $request->headers->get('Content-Type', ''), 2)[0]));
        if(!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type))
        {
            return Response::create('', 415);
        }
        if($request->server->get('QUERY_STRING', '') !== '')
        {
            return Response::create('', 400);
        }
        try
        {
            $data = json_decode($request->getContent(), false, 512, JSON_THROW_ON_ERROR);
        }
        catch(\JsonException $e)
        {
            return Response::create('', 400);
        }
        if(!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100)
        {
            return Response::create('', 400);
        }
        $checksum = 0;
        foreach($data->items as $item)
        {
            if(!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id)
            {
                return Response::create('', 400);
            }
            $checksum += (int) $item->id;
        }

        return JsonResponse::create(['count' => count($data->items), 'checksum' => $checksum]);
    }

    public function postUpload()
    {
        $request = $this->request();
        $contentType = $request->headers->get('Content-Type', '');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if($type !== 'multipart/form-data')
        {
            return Response::create('', 415);
        }
        $boundary = null;
        if(preg_match('/;\s*boundary\s*=\s*"([^"]*)"/i', $contentType, $matches))
        {
            $boundary = $matches[1];
        }
        else if(preg_match('/;\s*boundary\s*=\s*([^;\s]+)/i', $contentType, $matches))
        {
            $boundary = $matches[1];
        }
        if($boundary === null || $boundary === '')
        {
            return Response::create('', 400);
        }
        if($request->server->get('QUERY_STRING', '') !== '')
        {
            return Response::create('', 400);
        }
        $file = $request->files->get('file');
        if(!$file instanceof UploadedFile || $file->getError() !== UPLOAD_ERR_OK
            || $file->getClientOriginalName() === '' || $request->request->has('file'))
        {
            return Response::create('', 400);
        }
        $stream = fopen($file->getPathname(), 'rb');
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        while(!feof($stream))
        {
            $chunk = fread($stream, 65536);
            if($chunk !== false && $chunk !== '')
            {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }
        fclose($stream);

        return JsonResponse::create(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }
}
