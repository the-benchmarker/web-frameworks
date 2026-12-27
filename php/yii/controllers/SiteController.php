<?php

namespace app\controllers;

use Yii;
use yii\web\Controller;
use yii\web\Response;
use yii\web\UploadedFile;

class SiteController extends Controller
{
    public $enableCsrfValidation = false;

    public function actionIndex()
    {
        return '';
    }

    public function actionSerialization()
    {
        $query = Yii::$app->request->getQueryString();
        $parts = explode('&', $query);
        if (count($parts) !== 1) {
            return $this->errorResponse(400);
        }
        $pair = explode('=', $parts[0], 2);
        $name = urldecode($pair[0]);
        $seed = isset($pair[1]) ? urldecode($pair[1]) : '';
        if ($name !== 'seed' || !preg_match('/\A[a-z]{8}\z/D', $seed)) {
            return $this->errorResponse(400);
        }
        Yii::$app->response->format = Response::FORMAT_JSON;

        return array_fill(0, 100, ['seed' => $seed]);
    }

    public function actionDeserialization()
    {
        $type = strtolower(trim(explode(';', (string)Yii::$app->request->getContentType(), 2)[0]));
        if (!in_array($type, ['application/json', 'application/jsonrequest', 'text/x-json'], true)
            && !preg_match('/\A[a-z0-9!#$&^_.+-]+\/[a-z0-9!#$&^_.+-]+\+json\z/D', $type)) {
            return $this->errorResponse(415);
        }
        if (Yii::$app->request->getQueryString() !== '') {
            return $this->errorResponse(400);
        }
        try {
            $data = json_decode((string)Yii::$app->request->getRawBody(), false, 512, JSON_THROW_ON_ERROR);
        } catch (\JsonException $error) {
            return $this->errorResponse(400);
        }
        if (!is_object($data) || !isset($data->items) || !is_array($data->items) || count($data->items) !== 100) {
            return $this->errorResponse(400);
        }
        $checksum = 0;
        foreach ($data->items as $item) {
            if (!is_object($item) || !isset($item->id) || (!is_int($item->id) && !is_float($item->id))
                || !is_finite((float)$item->id) || $item->id < 0 || $item->id > 1000000
                || floor($item->id) !== (float)$item->id) {
                return $this->errorResponse(400);
            }
            $checksum += (int)$item->id;
        }
        Yii::$app->response->format = Response::FORMAT_JSON;

        return ['count' => count($data->items), 'checksum' => $checksum];
    }

    public function actionUpload()
    {
        $type = strtolower(trim(explode(';', (string)Yii::$app->request->getContentType(), 2)[0]));
        if ($type !== 'multipart/form-data') {
            return $this->errorResponse(415);
        }
        if (Yii::$app->request->getQueryString() !== '') {
            return $this->errorResponse(400);
        }
        // A text field cannot supply the file
        if (Yii::$app->request->getBodyParam('file') !== null) {
            return $this->errorResponse(400);
        }
        $files = UploadedFile::getInstancesByName('file');
        if (count($files) !== 1 || $files[0]->error !== UPLOAD_ERR_OK || $files[0]->name === '') {
            return $this->errorResponse(400);
        }
        $contents = file_get_contents($files[0]->tempName);
        if ($contents === false) {
            return $this->errorResponse(400);
        }
        $size = strlen($contents);
        Yii::$app->response->format = Response::FORMAT_JSON;

        return [
            'first_byte' => $size === 0 ? null : ord($contents[0]),
            'last_byte' => $size === 0 ? null : ord($contents[$size - 1]),
            'checksum' => hash('sha256', $contents),
        ];
    }

    private function errorResponse(int $status)
    {
        Yii::$app->response->statusCode = $status;

        return '';
    }
}
