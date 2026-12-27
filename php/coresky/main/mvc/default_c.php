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
        $boundary = null;
        foreach (array_slice(explode(';', $content_type), 1) as $parameter) {
            $pair = explode('=', $parameter, 2);
            if (2 === count($pair) && 'boundary' === strtolower(trim($pair[0]))) {
                $boundary = trim($pair[1]);
                if (strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"')) {
                    $boundary = substr($boundary, 1, -1);
                }
                break;
            }
        }
        # RFC 2046 section 5.1.1: 1-70 bchars, no trailing space
        if (null === $boundary || ! preg_match("/\A[0-9A-Za-z'()+_,.\/:?-](?:[0-9A-Za-z'()+_,.\/:? -]{0,68}[0-9A-Za-z'()+_,.\/:?-])?\z/", $boundary)) {
            return 400;
        }
        # PHP's multipart parser keeps only the last part of a repeated name and
        # accepts truncated bodies, so /upload reads the raw body instead
        $file = $this->single_file_part((string) file_get_contents('php://input'), $boundary);
        if (null === $file) {
            return 400;
        }
        $contents = $file['contents'];
        $size = strlen($contents);
        header('Content-Type: application/json');
        echo json_encode([
            'first_byte' => 0 === $size ? null : ord($contents[0]),
            'last_byte' => 0 === $size ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
        return true;
    }

    # The only selected file part named "file" of a multipart body, null when the body
    # is malformed, a text field supplies "file", or more than one file part is selected
    private function single_file_part($body, $boundary) {
        $delimiter = "\r\n--" . $boundary;
        # The first delimiter opens the body, so it has no leading CRLF
        $position = str_starts_with($body, '--' . $boundary) ? -2 : strpos($body, $delimiter);
        $file = null;

        while ($position !== false) {
            $position += strlen($delimiter);
            if (substr($body, $position, 2) === '--') {
                return $file;
            }
            if (substr($body, $position, 2) !== "\r\n") {
                return null;
            }
            $headersEnd = strpos($body, "\r\n\r\n", $position);
            $next = strpos($body, $delimiter, $position);
            if ($headersEnd === false || $next === false || $next < $headersEnd) {
                return null;
            }
            $headers = substr($body, $position + 2, $headersEnd - $position - 2);
            if (! preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                return null;
            }
            # Other form fields are irrelevant, only parts named "file" are examined
            if (preg_match('/\bname="file"/i', $headers)) {
                if (! preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
                    return null; # a text field cannot supply the file
                }
                if ($match[1] !== '') {
                    if ($file !== null) {
                        return null; # a repeated selected file part
                    }
                    $file = [
                        'filename' => $match[1],
                        'contents' => substr($body, $headersEnd + 4, $next - $headersEnd - 4),
                    ];
                }
            }
            $position = $next;
        }

        return null; # missing or malformed closing delimiter
    }
}
