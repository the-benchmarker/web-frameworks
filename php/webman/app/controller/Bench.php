<?php

namespace app\controller;

use support\Request;
use support\Response;

require_once dirname(__DIR__, 2) . '/Contract.php';

class Bench
{
    private function reply(Request $request, string $route, ?string $id = null): Response
    {
        [$status, $headers, $body] = \Contract::handle(
            $route, $id, $request->queryString(), $request->header('content-type', ''),
            fn () => $request->rawBody(),
            function () use ($request) {
                $file = $request->file('file');
                if (!$file instanceof \webman\Http\UploadFile || $file->getUploadErrorCode() !== UPLOAD_ERR_OK
                    || $file->getUploadName() === '') return null;
                $stream = fopen($file->getRealPath(), 'rb');
                return $stream === false ? null : $stream;
            }
        );
        return new Response($status, $headers, $body);
    }
    public function empty(Request $request): Response { return $this->reply($request, 'empty'); }
    public function user(Request $request, string $id): Response { return $this->reply($request, 'user', $id); }
    public function serialize(Request $request): Response { return $this->reply($request, 'serialize'); }
    public function deserialize(Request $request): Response { return $this->reply($request, 'deserialize'); }
    public function upload(Request $request): Response { return $this->reply($request, 'upload'); }
}
