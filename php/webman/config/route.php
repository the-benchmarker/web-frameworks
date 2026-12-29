<?php
/**
 * This file is part of webman.
 *
 * Licensed under The MIT License
 * For full copyright and license information, please see the MIT-LICENSE.txt
 * Redistributions of files must retain the above copyright notice.
 *
 * @author    walkor<walkor@workerman.net>
 * @copyright walkor<walkor@workerman.net>
 * @link      http://www.workerman.net/
 * @license   http://www.opensource.org/licenses/mit-license.php MIT License
 */

use Webman\Route;

Route::get('/', [app\controller\User::class, 'index']);
Route::get('/user/{id}', [app\controller\User::class, 'view']);
Route::post('/user', [app\controller\User::class, 'create']);
Route::get('/serialization', [app\controller\User::class, 'serialization']);
Route::post('/deserialization', [app\controller\User::class, 'deserialization']);
Route::post('/upload', [app\controller\User::class, 'upload']);
