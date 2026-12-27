<?php

declare(strict_types=1);

namespace App\Presenters;

use App\Responses\ErrorResponse;
use Nette\Application\IPresenter;
use Nette\Application\IResponse;
use Nette\Application\Request;
use Nette\Application\Responses\JsonResponse;

final class UploadPresenter implements IPresenter
{
    public function run(Request $request): IResponse
    {
        if (!$request->isMethod('POST')) {
            return new ErrorResponse(404);
        }
        $contentType = $_SERVER['CONTENT_TYPE'] ?? '';
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            return new ErrorResponse(415);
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
        if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
            return new ErrorResponse(400);
        }
        // PHP's own multipart parser drops unselected parts and keeps only the last
        // part of a repeated name, so enable_post_data_reading is off (see
        // config.yaml) and the raw body is checked here instead.
        $file = $this->singleFilePart((string)file_get_contents('php://input'), $boundary);
        if ($file === null) {
            return new ErrorResponse(400);
        }
        $contents = $file['contents'];
        $size = strlen($contents);

        return new JsonResponse([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }

    /**
     * The single selected file part named "file" of a multipart body, null when the
     * body is malformed, a text field supplies "file", or more than one file part is
     * selected. Parts with filename="" are unselected inputs and are ignored.
     */
    private function singleFilePart(string $body, string $boundary): ?array
    {
        $delimiter = "\r\n--" . $boundary;
        // The first delimiter opens the body, so it has no leading CRLF.
        $position = str_starts_with($body, '--' . $boundary) ? -2 : strpos($body, $delimiter);
        if ($position === false) {
            return null;
        }
        $file = null;

        while (true) {
            $position += strlen($delimiter);
            if (substr($body, $position, 2) === '--') {
                // Closing delimiter: only optional CRLF and epilogue may follow.
                $rest = substr($body, $position + 2);
                if ($rest !== '' && !str_starts_with($rest, "\r\n")) {
                    return null; // trailing garbage after closing delimiter
                }
                return $file;
            }
            if (substr($body, $position, 2) !== "\r\n") {
                return null;
            }
            $position += 2;
            $headersEnd = strpos($body, "\r\n\r\n", $position);
            if ($headersEnd === false) {
                return null;
            }
            $headers = substr($body, $position, $headersEnd - $position);
            if (!preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                return null;
            }
            $contentStart = $headersEnd + 4;
            // Find the next real delimiter: \r\n--boundary followed by CRLF or --.
            $next = false;
            $searchFrom = $contentStart;
            while (($candidate = strpos($body, $delimiter, $searchFrom)) !== false) {
                $after = $candidate + strlen($delimiter);
                $tag = substr($body, $after, 2);
                if ($tag === "\r\n" || $tag === '--') {
                    $next = $candidate;
                    break;
                }
                $searchFrom = $candidate + 1;
            }
            if ($next === false) {
                return null; // missing closing delimiter
            }
            // Other form fields are irrelevant, only parts named "file" are examined.
            if (preg_match('/\bname="file"/i', $headers)) {
                if (!preg_match('/\bfilename="([^"]*)"/i', $headers, $match)) {
                    return null; // a text field cannot supply the file
                }
                if ($match[1] !== '') {
                    if ($file !== null) {
                        return null; // a repeated selected file part
                    }
                    $file = [
                        'filename' => $match[1],
                        'contents' => substr($body, $contentStart, $next - $contentStart),
                    ];
                }
            }
            $position = $next;
        }
    }
}
