<?php

use Phalcon\Mvc\Micro;

$app = new Micro();

$queryParts = static function (): array {
    $query = $_SERVER["QUERY_STRING"] ?? "";
    if ($query === "") {
        return [];
    }
    $parts = explode("&", $query);
    foreach ($parts as $index => $part) {
        if (urldecode(explode("=", $part, 2)[0]) === "_url") {
            unset($parts[$index]);
            break; // Remove only the parameter prepended by nginx.
        }
    }
    return array_values($parts);
};

$app->get(
    '/',
    function () use ($app) {
        $response = $app->response;
        $response->setStatusCode(200, "OK");
        $response->setContent("");

        return $response;
    }
);

$app->get(
    '/user/{id}',
    function ($id) use ($app) {
        $id = urldecode($id); // Phalcon matches the raw (encoded) path
        if (!preg_match('/\A[0-9]{8}\z/D', $id)) {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }

        $response = $app->response;
        $response->setStatusCode(200, "OK");
        $response->setJsonContent(["id" => $id]);

        return $response;
    }
);

$app->post(
    '/user',
    function () use ($app) {
        $response = $app->response;
        $response->setStatusCode(200, "OK");
        $response->setContent("");

        return $response;
    }
);

$app->get(
    '/serialization',
    function () use ($app, $queryParts) {
        $parts = $queryParts();
        if (count($parts) !== 1) {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }
        $pair = explode("=", $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : "";
        if ($name !== "seed" || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }

        $response = $app->response;
        $response->setStatusCode(200, "OK");
        $response->setJsonContent(array_fill(0, 100, ["seed" => $seed]));

        return $response;
    }
);

$app->post(
    '/deserialization',
    function () use ($app, $queryParts) {
        $request = $app->request;
        $type = strtolower(trim(explode(";", $request->getContentType() ?? "", 2)[0]));
        if (!in_array($type, ["application/json", "application/jsonrequest", "text/x-json"], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            $response = $app->response;
            $response->setStatusCode(415, "Unsupported Media Type");
            $response->setContent("");

            return $response;
        }
        if ($queryParts() !== []) {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }
        try {
            $data = json_decode($request->getRawBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (JsonException $error) {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float) $item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float) $item->id) {
                $response = $app->response;
                $response->setStatusCode(400, "Bad Request");
                $response->setContent("");

                return $response;
            }
            $checksum += (int) $item->id;
        }

        $response = $app->response;
        $response->setStatusCode(200, "OK");
        $response->setJsonContent(["count" => count($data->items), "checksum" => $checksum]);

        return $response;
    }
);

// The single selected file part named "file" of a multipart body, null when the
// body is malformed, a text field supplies "file", or more than one file part is
// selected. Parts with filename="" are unselected inputs and are ignored.
$singleFilePart = function (string $body, string $boundary): ?array {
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
};

$app->post(
    '/upload',
    function () use ($app, $singleFilePart) {
        $request = $app->request;
        $contentType = $request->getContentType() ?? "";
        $type = strtolower(trim(explode(";", $contentType, 2)[0]));
        if ($type !== "multipart/form-data") {
            $response = $app->response;
            $response->setStatusCode(415, "Unsupported Media Type");
            $response->setContent("");

            return $response;
        }
        $boundary = null;
        foreach (array_slice(explode(";", $contentType), 1) as $parameter) {
            $pair = explode("=", $parameter, 2);
            if (count($pair) === 2 && strtolower(trim($pair[0])) === "boundary") {
                $boundary = trim($pair[1]);
                if (strlen($boundary) >= 2 && $boundary[0] === '"' && str_ends_with($boundary, '"')) {
                    $boundary = substr($boundary, 1, -1);
                }
                break;
            }
        }
        // RFC 2046 section 5.1.1: 1-70 bchars, no trailing space.
        if ($boundary === null || !preg_match("/\A[0-9A-Za-z'()+_,.\/:?=-](?:[0-9A-Za-z'()+_,.\/:? =-]{0,68}[0-9A-Za-z'()+_,.\/:?=-])?\z/", $boundary)) {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }
        // PHP's own multipart parser drops unselected parts and keeps only the last
        // part of a repeated name, so enable_post_data_reading is off (see
        // config.yaml) and the raw body is checked here instead.
        $file = $singleFilePart((string) $request->getRawBody(), $boundary);
        if ($file === null) {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }
        $contents = $file["contents"];
        $size = strlen($contents);

        $response = $app->response;
        $response->setStatusCode(200, "OK");
        $response->setJsonContent([
            "first_byte" => $size === 0 ? null : ord($contents[0]),
            "last_byte" => $size === 0 ? null : ord($contents[$size - 1]),
            "checksum" => hash("sha256", $contents),
        ]);

        return $response;
    }
);

$app->handle(
    $_SERVER["REQUEST_URI"]
);
