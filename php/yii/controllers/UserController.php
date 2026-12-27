<?php

namespace app\controllers;

use Yii;
use yii\web\Controller;
use yii\web\Response;

class UserController extends Controller
{
    public $enableCsrfValidation = false;

    public function actionIndex()
    {
        if (Yii::$app->request->getMethod() !== 'POST') {
            Yii::$app->response->statusCode = 404;

            return '';
        }

        return '';
    }

    public function actionSearch($id)
    {
        if (Yii::$app->request->getMethod() !== 'GET') {
            Yii::$app->response->statusCode = 404;

            return '';
        }
        // Yii matches rules against the urldecoded path with a `$` anchor that
        // tolerates one trailing newline, so cross-check the raw request URL
        $url = (string)Yii::$app->request->getUrl();
        $pos = strpos($url, '?');
        $path = urldecode($pos === false ? $url : substr($url, 0, $pos));
        if (!is_string($id) || !preg_match('/\A[0-9]{8}\z/D', $id) || $path !== '/user/' . $id) {
            Yii::$app->response->statusCode = 400;

            return '';
        }
        Yii::$app->response->format = Response::FORMAT_JSON;

        return ['id' => $id];
    }
}
