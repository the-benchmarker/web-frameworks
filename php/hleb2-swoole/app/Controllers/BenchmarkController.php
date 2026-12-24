<?php

namespace App\Controllers;

use Hleb\Base\Controller;
use Hleb\Static\Request;
use Hleb\Static\Response;

require_once dirname(__DIR__, 2) . '/Contract.php';

class BenchmarkController extends Controller
{
    private function respond(string $route): void
    {
        $id = $route === 'user' ? Request::param('id')->asString() : null;
        [$status, $headers, $body] = \Contract::handle(
            $route, $id, Request::getUri()->getQuery(), Request::getHeaderLine('Content-Type'),
            fn () => Request::getRawBody(), function () {
                $file = Request::getFiles('file');
                if ($file instanceof \Psr\Http\Message\UploadedFileInterface) {
                    return $file->getError() === UPLOAD_ERR_OK && $file->getClientFilename() !== '' ? $file->getStream() : null;
                }
                return \Contract::uploaded($file);
            }
        );
        Response::set($body, $status);
        Response::addHeaders($headers);
    }

    public function empty(): void
    {
        $this->respond('empty');
    }

    public function user(): void
    {
        $this->respond('user');
    }

    public function serialize(): void
    {
        $this->respond('serialize');
    }

    public function deserialize(): void
    {
        $this->respond('deserialize');
    }

    public function upload(): void
    {
        $this->respond('upload');
    }
}
