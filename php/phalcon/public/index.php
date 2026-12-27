<?php

use Phalcon\Mvc\Micro;

$app = new Micro();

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
    function () use ($app) {
        $query = $_SERVER["QUERY_STRING"] ?? "";
        $parts = explode("&", $query);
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
    function () use ($app) {
        $request = $app->request;
        $type = strtolower(trim(explode(";", $request->getContentType() ?? "", 2)[0]));
        if (!in_array($type, ["application/json", "application/jsonrequest", "text/x-json"], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            $response = $app->response;
            $response->setStatusCode(415, "Unsupported Media Type");
            $response->setContent("");

            return $response;
        }
        if (($_SERVER["QUERY_STRING"] ?? "") !== "") {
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

$app->post(
    '/upload',
    function () use ($app) {
        $request = $app->request;
        $type = strtolower(trim(explode(";", $request->getContentType() ?? "", 2)[0]));
        if ($type !== "multipart/form-data") {
            $response = $app->response;
            $response->setStatusCode(415, "Unsupported Media Type");
            $response->setContent("");

            return $response;
        }
        if (($_SERVER["QUERY_STRING"] ?? "") !== "") {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }
        $files = $request->getUploadedFiles();
        $file = $files["file"] ?? null;
        if ($file === null) {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }
        // Phalcon 5 returns uploaded files as Phalcon\Http\Request\File objects
        $filename = is_object($file) && method_exists($file, "getName") ? $file->getName() : (is_array($file) ? ($file["name"] ?? "") : "");
        $error = is_object($file) && method_exists($file, "getError") ? $file->getError() : (is_array($file) ? ($file["error"] ?? UPLOAD_ERR_NO_FILE) : UPLOAD_ERR_NO_FILE);
        $tempName = is_object($file) && method_exists($file, "getTempName") ? $file->getTempName() : (is_array($file) ? ($file["tmp_name"] ?? "") : "");
        if ($error !== UPLOAD_ERR_OK || $filename === "" || $tempName === "") {
            $response = $app->response;
            $response->setStatusCode(400, "Bad Request");
            $response->setContent("");

            return $response;
        }
        $stream = fopen($tempName, "rb");
        $hash = hash_init("sha256");
        $first = null;
        $last = null;
        while (!feof($stream)) {
            $chunk = fread($stream, 65536);
            if ($chunk !== false && $chunk !== "") {
                $first ??= ord($chunk[0]);
                $last = ord($chunk[strlen($chunk) - 1]);
                hash_update($hash, $chunk);
            }
        }
        fclose($stream);

        $response = $app->response;
        $response->setStatusCode(200, "OK");
        $response->setJsonContent(["first_byte" => $first, "last_byte" => $last, "checksum" => hash_final($hash)]);

        return $response;
    }
);

$app->handle(
    $_SERVER["REQUEST_URI"]
);
