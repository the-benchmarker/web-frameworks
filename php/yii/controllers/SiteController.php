<?php

namespace app\controllers;

use yii\web\Controller;
use yii\web\Response;

require_once dirname(__DIR__) . '/Contract.php';

class SiteController extends Controller
{
    private function respond(string $route, ?string $id = null): string
    {
        [$status, $headers, $body] = \Contract::handle(
            $route, $id, $_SERVER['QUERY_STRING'] ?? '', $_SERVER['CONTENT_TYPE'] ?? '',
            fn () => file_get_contents('php://input'),
            fn () => \Contract::uploaded($_FILES['file'] ?? null)
        );
        $response = \Yii::$app->response;
        $response->format = Response::FORMAT_RAW;
        $response->statusCode = $status;
        foreach ($headers as $key => $value) $response->headers->set($key, $value);
        return $body;
    }

    public function actionIndex(): string
    {
        return $this->respond('empty');
    }

    public function actionUser(string $id): string
    {
        return $this->respond('user', $id);
    }

    public function actionCreate(): string
    {
        return $this->respond('empty');
    }

    public function actionSerialize(): string
    {
        return $this->respond('serialize');
    }

    public function actionDeserialize(): string
    {
        return $this->respond('deserialize');
    }

    public function actionUpload(): string
    {
        return $this->respond('upload');
    }
}
