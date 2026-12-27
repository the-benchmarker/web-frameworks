<?php

namespace App\Controllers;

use Framework\MVC\Controller;

final class Upload extends Controller
{
    public function create()
    {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $this->response->setStatus(415)->setBody('');
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return $this->response->setStatus(400)->setBody('');
        }
        $file = $_FILES['file'] ?? null;
        if ($file === null || !isset($file['name']) || $file['name'] === '' || $file['error'] !== UPLOAD_ERR_OK) {
            return $this->response->setStatus(400)->setBody('');
        }
        $stream = fopen($file['tmp_name'], 'rb');
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        while (!feof($stream)) {
            $chunk = fread($stream, 65536);
            if ($chunk !== false && $chunk !== '') {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }
        fclose($stream);

        return $this->response->setJson(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
    }
}
