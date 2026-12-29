<?php

namespace App;

use Cubex\Controller\Controller;
use Packaged\Http\Response;
use Packaged\Http\Responses\JsonResponse;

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
        foreach(array_slice(explode(';', $contentType), 1) as $parameter)
        {
            $pair = explode('=', $parameter, 2);
            if(count($pair) === 2 && strtolower(trim($pair[0])) === 'boundary')
            {
                $boundary = trim($pair[1]);
                if(strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"'))
                {
                    $boundary = substr($boundary, 1, -1);
                }
                break;
            }
        }
        // RFC 2046 section 5.1.1: 1-70 bchars (including '='), no trailing space.
        if($boundary === null
            || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary))
        {
            return Response::create('', 400);
        }
        // A query parameter cannot supply the file, but unrelated query parameters
        // are allowed; the file is read from the raw body only.
        // PHP's own multipart parser drops unselected parts and keeps only the last
        // part of a repeated name, so enable_post_data_reading is off (see
        // config.yaml) and the raw body is checked here.
        $file = self::singleFilePart($request->getContent(), $boundary);
        if($file === null)
        {
            return Response::create('', 400);
        }
        $contents = $file['contents'];
        $size = strlen($contents);

        return JsonResponse::create([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]);
    }

    /**
     * The position just past a delimiter line that begins with '--'.$boundary at
     * $position, or null when those bytes are delimiter-like content rather than a
     * real delimiter. A part delimiter is followed by optional transport padding and
     * CRLF; the closing delimiter is followed by '--', optional padding, and then the
     * end of the body or a final CRLF. Anything else is trailing garbage.
     *
     * @return array{0: 'part'|'close', 1: int}|null
     */
    protected static function delimiterLine(string $body, int $position): ?array
    {
        $length = strlen($body);
        while($position < $length && ($body[$position] === ' ' || $body[$position] === "\t"))
        {
            $position++; // transport padding
        }
        if(substr($body, $position, 2) === '--')
        {
            $position += 2;
            while($position < $length && ($body[$position] === ' ' || $body[$position] === "\t"))
            {
                $position++;
            }
            if($position === $length || ($position + 2 === $length && substr($body, $position, 2) === "\r\n"))
            {
                return ['close', $position === $length ? $position : $position + 2];
            }
            return null; // trailing garbage after the closing delimiter
        }
        if(substr($body, $position, 2) === "\r\n")
        {
            return ['part', $position + 2];
        }
        return null; // delimiter-like bytes inside the content
    }

    /**
     * The position of the '--' opening the next real delimiter line at or after
     * $offset, skipping delimiter-like bytes inside the content, or null when the
     * body has no further delimiter.
     */
    protected static function nextDelimiter(string $body, string $delimiter, int $offset): ?int
    {
        while(($position = strpos($body, "\r\n".$delimiter, $offset)) !== false)
        {
            if(self::delimiterLine($body, $position + 2 + strlen($delimiter)) !== null)
            {
                return $position + 2;
            }
            $offset = $position + 1;
        }
        return null;
    }

    /**
     * The single selected file part named "file" of a multipart body, null when the
     * body is malformed, a text field supplies "file", or more than one file part is
     * selected. Parts with filename="" are unselected inputs and are ignored.
     */
    protected static function singleFilePart(string $body, string $boundary): ?array
    {
        $delimiter = '--'.$boundary;
        $file = null;

        // The body opens with the first delimiter, possibly after a preamble.
        $position = str_starts_with($body, $delimiter) ? 0 : strpos($body, "\r\n".$delimiter);
        if($position === false)
        {
            return null;
        }
        if($position > 0)
        {
            $position += 2; // skip the CRLF preceding the delimiter
        }

        while(true)
        {
            $line = self::delimiterLine($body, $position + strlen($delimiter));
            if($line === null)
            {
                // Delimiter-like bytes in the content, not a real delimiter line.
                $next = strpos($body, "\r\n".$delimiter, $position + 1);
                if($next === false)
                {
                    return null;
                }
                $position = $next + 2;
                continue;
            }
            [$type, $contentStart] = $line;
            if($type === 'close')
            {
                return $file;
            }
            $headersEnd = strpos($body, "\r\n\r\n", $contentStart);
            if($headersEnd === false)
            {
                return null; // truncated part headers
            }
            $headers = substr($body, $contentStart, $headersEnd - $contentStart);
            if(!preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers))
            {
                return null;
            }
            $next = self::nextDelimiter($body, $delimiter, $headersEnd + 4);
            if($next === null)
            {
                return null; // missing closing delimiter
            }
            // Other form fields are irrelevant, only parts named "file" are examined.
            if(preg_match('/\bname="file"/i', $headers))
            {
                if(!preg_match('/\bfilename="([^"]*)"/i', $headers, $match))
                {
                    return null; // a text field cannot supply the file
                }
                if($match[1] !== '')
                {
                    if($file !== null)
                    {
                        return null; // a repeated selected file part
                    }
                    // The CRLF preceding the next delimiter is not part of the content.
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
