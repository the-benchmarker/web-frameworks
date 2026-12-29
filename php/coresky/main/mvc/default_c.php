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
            return $this->status(400);
        }
        header('Content-Type: application/json');
        echo json_encode(['id' => $id]);
        return true;
    }

    function a_serialization() {
        # validate the raw query string to detect repeated or encoded parameter names
        $parts = explode('&', $_SERVER['QUERY_STRING'] ?? '');
        if (count($parts) !== 1) {
            return $this->status(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ('seed' !== $name || ! preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->status(400);
        }
        header('Content-Type: application/json');
        echo json_encode(array_fill(0, 100, ['seed' => $seed]));
        return true;
    }

    function a_deserialization() {
        $type = strtolower(trim(explode(';', $_SERVER['CONTENT_TYPE'] ?? '', 2)[0]));
        if (! in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && ! preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->status(415);
        }
        if (($_SERVER['QUERY_STRING'] ?? '') !== '') {
            return $this->status(400);
        }
        try {
            $data = json_decode(file_get_contents('php://input'), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $e) {
            return $this->status(400);
        }
        if (! is_object($data) || ! isset($data->items) || ! is_array($data->items) || count($data->items) !== 100) {
            return $this->status(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (! is_object($item) || ! isset($item->id) || (! is_int($item->id) && ! is_float($item->id))
                || ! is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                return $this->status(400);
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
            return $this->status(415);
        }
        # A query parameter cannot supply the file, but unrelated query
        # parameters are allowed; the file is read from the raw body only.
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
        # RFC 2046 section 5.1.1: 1-70 bchars (including '='), no trailing space
        if (null === $boundary || ! preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
            return $this->status(400);
        }
        # PHP's multipart parser keeps only the last part of a repeated name and
        # accepts truncated bodies, so /upload reads the raw body instead
        $file = $this->single_file_part((string) file_get_contents('php://input'), $boundary);
        if (null === $file) {
            return $this->status(400);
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

    private function status($code) {
        http_response_code($code);

        return true;
    }

    # The position just past a delimiter line that begins with '--'.$boundary at
    # $position, or null when those bytes are delimiter-like content rather than a
    # real delimiter. A part delimiter is followed by optional transport padding and
    # CRLF; the closing delimiter is followed by '--', optional padding, and then the
    # end of the body or a final CRLF. Anything else is trailing garbage.
    # Returns array('part'|'close', end position) or null.
    private function delimiter_line($body, $position) {
        $length = strlen($body);
        while ($position < $length && (' ' === $body[$position] || "\t" === $body[$position])) {
            $position++; # transport padding
        }
        if ('--' === substr($body, $position, 2)) {
            $position += 2;
            while ($position < $length && (' ' === $body[$position] || "\t" === $body[$position])) {
                $position++;
            }
            if ($position === $length || ($position + 2 === $length && "\r\n" === substr($body, $position, 2))) {
                return ['close', $position === $length ? $position : $position + 2];
            }
            return null; # trailing garbage after the closing delimiter
        }
        if ("\r\n" === substr($body, $position, 2)) {
            return ['part', $position + 2];
        }
        return null; # delimiter-like bytes inside the content
    }

    # The position of the '--' opening the next real delimiter line at or after
    # $offset, skipping delimiter-like bytes inside the content, or null when the
    # body has no further delimiter.
    private function next_delimiter($body, $delimiter, $offset) {
        while (false !== ($position = strpos($body, "\r\n" . $delimiter, $offset))) {
            if (null !== $this->delimiter_line($body, $position + 2 + strlen($delimiter))) {
                return $position + 2;
            }
            $offset = $position + 1;
        }
        return null;
    }

    # The only selected file part named "file" of a multipart body, null when the body
    # is malformed, a text field supplies "file", or more than one file part is selected
    private function single_file_part($body, $boundary) {
        $delimiter = '--' . $boundary;
        $file = null;

        # The body opens with the first delimiter, possibly after a preamble
        $position = str_starts_with($body, $delimiter) ? 0 : strpos($body, "\r\n" . $delimiter);
        if (false === $position) {
            return null;
        }
        if ($position > 0) {
            $position += 2; # skip the CRLF preceding the delimiter
        }

        while (true) {
            $line = $this->delimiter_line($body, $position + strlen($delimiter));
            if (null === $line) {
                # Delimiter-like bytes in the content, not a real delimiter line
                $next = strpos($body, "\r\n" . $delimiter, $position + 1);
                if (false === $next) {
                    return null;
                }
                $position = $next + 2;
                continue;
            }
            [$type, $content_start] = $line;
            if ('close' === $type) {
                return $file;
            }
            $headersEnd = strpos($body, "\r\n\r\n", $content_start);
            if (false === $headersEnd) {
                return null; # truncated part headers
            }
            $headers = substr($body, $content_start, $headersEnd - $content_start);
            if (! preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                return null;
            }
            $next = $this->next_delimiter($body, $delimiter, $headersEnd + 4);
            if (null === $next) {
                return null; # missing closing delimiter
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
                    # The CRLF preceding the next delimiter is not part of the content
                    $file = [
                        'filename' => $match[1],
                        'contents' => substr($body, $headersEnd + 4, $next - 2 - ($headersEnd + 4)),
                    ];
                }
            }
            $position = $next;
        }
    }
}
