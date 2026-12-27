<?php

declare(strict_types=1);

namespace App\Presenters;

use App\Responses\ErrorResponse;
use Nette\Application\IPresenter;
use Nette\Application\IResponse;
use Nette\Application\Request;
use Nette\Application\Responses\JsonResponse;
use Nette\Http\FileUpload;

final class UploadPresenter implements IPresenter
{
    public function run(Request $request): IResponse
    {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if ($type !== 'multipart/form-data') {
            return new ErrorResponse(415);
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return new ErrorResponse(400);
        }
        // A text field cannot supply the file
        if ($request->getPost('file') !== null) {
            return new ErrorResponse(400);
        }
        $file = $request->getFiles()['file'] ?? null;
        if (!$file instanceof FileUpload || !$file->isOk() || $file->getName() === '') {
            return new ErrorResponse(400);
        }
        $contents = $file->getContents();
        if ($contents === null) {
            return new ErrorResponse(400);
        }
        $size = strlen($contents);

        return new JsonResponse([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }
}
