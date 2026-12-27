<?php


class default_c extends Controller
{
    use HOOK_D;

    function head_y($action) {
    }

    function tail_y() {
    }

    function empty_a() {
        return true;
    }

    function a_user() {
        return true;
    }

    function a_id($id) {
        $id = urldecode($id); # route segments are not decoded
        if (! preg_match('/\A[0-9]{8}\z/D', $id)) {
            return 400;
        }
        header('Content-Type: application/json');
        echo json_encode(['id' => $id]);
        return true;
    }

    function a_serialization() {
        # validate the raw query string to detect repeated or encoded parameter names
        $parts = explode('&', $_SERVER['QUERY_STRING'] ?? '');
        if (count($parts) !== 1) {
            return 400;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ('seed' !== $name || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return 400;
        }
        header('Content-Type: application/json');
        echo json_encode(array_fill(0, 100, ['seed' => $seed]));
        return true;
    }

    function a_deserialization() {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return 415;
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return 400;
        }
        try {
            $data = json_decode(file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $e) {
            return 400;
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return 400;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return 400;
            }
            $checksum += (int) $item->id;
        }
        header('Content-Type: application/json');
        echo json_encode(['count' => count($data->items), 'checksum' => $checksum]);
        return true;
    }

    function a_upload() {
        $content_type = $_SERVER['CONTENT_TYPE'] ?? '';
        if ('multipart/form-data' !== strtolower(trim(explode(';', $content_type, 2)[0]))) {
            return 415;
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return 400;
        }
        # RFC 2046 boundary: 1-70 characters from a restricted set
        $boundary = null;
        foreach (array_slice(explode(';', $content_type), 1) as $parameter) {
            $pair = explode('=', $parameter, 2);
            if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
                $boundary = trim($pair[1]);
                if (str_starts_with($boundary, '"')) {
                    $boundary = substr($boundary, 1, -1);
                }
                break;
            }
        }
        if (null === $boundary || ! preg_match('/\A[A-Za-z0-9\'()+_,.\/:=? -]{1,70}\z/D', $boundary)) {
            return 400;
        }
        $file = $_FILES['file'] ?? null;
        if (! is_array($file) || ($file['error'] ?? UPLOAD_ERR_NO_FILE) !== UPLOAD_ERR_OK
            || ($file['name'] ?? '') === '' || ! is_uploaded_file($file['tmp_name'] ?? '')) {
            return 400;
        }
        if (isset($_POST['file'])) { # a text field cannot supply the file
            return 400;
        }
        $stream = fopen($file['tmp_name'], 'rb');
        $hash = hash_init('sha256');
        $first = null;
        $last = null;
        while (! feof($stream)) {
            $chunk = fread($stream, 65536);
            if ($chunk !== false && $chunk !== '') {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }
        fclose($stream);
        header('Content-Type: application/json');
        echo json_encode(['first_byte' => $first, 'last_byte' => $last, 'checksum' => hash_final($hash)]);
        return true;
    }
}
