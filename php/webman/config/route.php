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

Route::get('/', [app\controller\Bench::class, 'empty']);
Route::get('/user/{id}', [app\controller\Bench::class, 'user']);
Route::post('/user', [app\controller\Bench::class, 'empty']);
Route::get('/serialization', [app\controller\Bench::class, 'serialize']);
Route::post('/deserialization', [app\controller\Bench::class, 'deserialize']);
Route::post('/upload', [app\controller\Bench::class, 'upload']);
