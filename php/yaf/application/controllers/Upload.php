<?php

class UploadController extends Yaf_Controller_Abstract
{
    public function indexAction()
    {
        $contentType = $_SERVER['CONTENT_TYPE'] ?? '';
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            http_response_code(415);
            return;
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            http_response_code(400);
            return;
        }
        if (!$this->isValidBoundary($contentType)) {
            http_response_code(400);
            return;
        }
        $file = $_FILES['file'] ?? null;
        // A text field named "file" must not stand in for the uploaded file.
        if (!is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK
            || ($file['name'] ?? '') === '' || isset($_POST['file'])) {
            http_response_code(400);
            return;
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

        $this->getResponse()->setHeader('Content-Type', 'application/json');
        $this->getResponse()->setBody(json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]));
    }

    /**
     * Validate the multipart boundary parameter against RFC 2046 bchars.
     */
    private function isValidBoundary(string $contentType): bool
    {
        if (!preg_match('/;\s*boundary\s*=\s*(?:"([^"]*)"|([^;]*))/i', $contentType, $matches)) {
            return false;
        }
        $boundary = $matches[1] !== '' ? $matches[1] : trim($matches[2] ?? '');
        if ($boundary === '' || str_ends_with($boundary, ' ')) {
            return false;
        }

        return (bool) preg_match('/\A[0-9A-Za-z\'()+_,.\/:=? -]+\z/D', $boundary);
    }
}
