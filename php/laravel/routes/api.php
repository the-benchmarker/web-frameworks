<?php

require_once __DIR__ . '/../Contract.php';

use Illuminate\Support\Facades\Route;
use Illuminate\Http\Request;

Route::get('/', fn (Request $request) => Contract::foundation($request, 'empty'));
Route::get('/user/{id}', fn (Request $request, string $id) => Contract::foundation($request, 'user', $id));
Route::post('/user', fn (Request $request) => Contract::foundation($request, 'empty'));
Route::get('/serialization', fn (Request $request) => Contract::foundation($request, 'serialize'));
Route::post('/deserialization', fn (Request $request) => Contract::foundation($request, 'deserialize'));
Route::post('/upload', fn (Request $request) => Contract::foundation($request, 'upload'));
