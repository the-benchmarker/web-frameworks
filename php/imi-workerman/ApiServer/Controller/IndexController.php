<?php

namespace ImiApp\ApiServer\Controller;

use Imi\Server\Http\Route\Annotation\Route;
use Imi\Server\Http\Route\Annotation\Action;
use Imi\Server\Http\Controller\HttpController;
use Imi\Server\Http\Route\Annotation\Controller;
use Imi\Server\Http\Message\Contract\IHttpResponse;

/**
 * @Controller
 */
class IndexController extends HttpController
{
    /**
     * @Action
     * @Route(url="/", method="GET")
     * @return mixed
     */
    public function index(): IHttpResponse
    {
        // Workerman does not send a Date header, so add one explicitly.
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/user/{id}", method="GET")
     * @return mixed
     */
    public function get($id): IHttpResponse
    {
        // The router matches the raw (still percent-encoded) request path.
        $id = urldecode((string) $id);
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            $this->response->setStatus(400);
            return $this->response;
        }

        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        $this->response->getBody()->write(json_encode(['id' => $id]));
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/user", method="POST")
     */
    public function create(): IHttpResponse
    {
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/serialization", method="GET")
     * @return mixed
     */
    public function serialization(): IHttpResponse
    {
        // IMI rebuilds the URI query from parsed parameters, so read the raw
        // query string from the underlying Workerman request instead.
        $query = $this->request->getWorkermanRequest()->queryString();
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            $this->response->setStatus(400);
            return $this->response;
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            $this->response->setStatus(400);
            return $this->response;
        }

        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        $this->response->getBody()->write(json_encode(array_fill(0, 100, ['seed' => $seed])));
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/deserialization", method="POST")
     * @return mixed
     */
    public function deserialization(): IHttpResponse
    {
        $type = strtolower(trim(explode(';', $this->request->getHeaderLine('Content-Type'), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            $this->response->setStatus(415);
            return $this->response;
        }
        if ($this->request->getWorkermanRequest()->queryString() !== '') {
            $this->response->setStatus(400);
            return $this->response;
        }
        try {
            $data = json_decode($this->request->getBody()->getContents(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            $this->response->setStatus(400);
            return $this->response;
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            $this->response->setStatus(400);
            return $this->response;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                $this->response->setStatus(400);
                return $this->response;
            }
            $checksum += (int) $item->id;
        }

        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        $this->response->getBody()->write(json_encode(['count' => count($data->items), 'checksum' => $checksum]));
        return $this->response;
    }

    /**
     * @Action
     * @Route(url="/upload", method="POST")
     * @return mixed
     */
    public function upload(): IHttpResponse
    {
        $contentType = $this->request->getHeaderLine('Content-Type');
        $type = strtolower(trim(explode(';', $contentType, 2)[0]));
        if ($type !== 'multipart/form-data') {
            $this->response->setStatus(415);
            return $this->response;
        }
        $boundary = $this->boundaryFromType($contentType);
        if ($boundary === null) {
            $this->response->setStatus(400);
            return $this->response;
        }
        if ($this->request->getWorkermanRequest()->queryString() !== '') {
            $this->response->setStatus(400);
            return $this->response;
        }
        // The framework keeps only the last part of a repeated name and drops unselected
        // parts, so the raw body is validated here instead of the uploaded files.
        $file = $this->singleFilePart($this->request->getBody()->getContents(), $boundary);
        if ($file === null) {
            $this->response->setStatus(400);
            return $this->response;
        }
        $contents = $file['contents'];
        $size = strlen($contents);

        $this->response->setHeader('Content-Type', 'application/json');
        $this->response->setHeader('Date', gmdate('D, d M Y H:i:s') . ' GMT');
        $this->response->getBody()->write(json_encode([
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ]));
        return $this->response;
    }

    /**
     * The boundary parameter of a multipart Content-Type header, null when it is
     * missing or not a valid RFC 2046 boundary.
     */
    private function boundaryFromType(string $contentType): ?string
    {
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
        if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?-](?:[0-9A-Za-z'()+_,.\/:? -]{0,68}[0-9A-Za-z'()+_,.\/:?-])?\z/", $boundary)) {
            return null;
        }

        return $boundary;
    }

    /**
     * The only selected file part of the "file" field, null for a malformed body,
     * a text "file" field, or anything but exactly one selected file.
     */
    private function singleFilePart(string $body, string $boundary): ?array
    {
        $delimiter = "\r\n--".$boundary;
        $position = str_starts_with($body, '--'.$boundary) ? -2 : strpos($body, $delimiter);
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
            if (!preg_match('/^Content-Disposition:\s*form-data\s*;/im', $headers)) {
                return null;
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
                        'contents' => substr($body, $headersEnd + 4, $next - $headersEnd - 4),
                    ];
                }
            }
            $position = $next;
        }

        return null; // missing or malformed closing delimiter
    }
}
