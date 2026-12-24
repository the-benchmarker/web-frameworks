<?php

$config = [
    'id' => 'basic',
    'basePath' => dirname(__DIR__),
    'aliases' => [
        '@bower' => '@vendor/bower-asset',
        '@npm'   => '@vendor/npm-asset',
    ],
    'components' => [
        'request' => [
            'cookieValidationKey' => 'mBO2FH2t7yszxSq_zltjvhVefvfClqjN',
        ],
        'user' => [
            'enableSession' => false,
            'enableAutoLogin' => false,
        ],
        'urlManager' => [
            'enablePrettyUrl' => true,
            'enableStrictParsing' => true,
            'showScriptName' => false,
            'rules' => [
                'GET ' => 'site/index',
                'GET user/<id>' => 'site/user',
                'POST user' => 'site/create',
                'GET serialization' => 'site/serialize',
                'POST deserialization' => 'site/deserialize',
                'POST upload' => 'site/upload',
            ],
        ]
    ],
];

return $config;
