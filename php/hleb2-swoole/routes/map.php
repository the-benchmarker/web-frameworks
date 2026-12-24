<?php

Route::get('/')->controller(\App\Controllers\BenchmarkController::class, 'empty');
Route::get('/user/{id}')->controller(\App\Controllers\BenchmarkController::class, 'user');
Route::post('/user')->controller(\App\Controllers\BenchmarkController::class, 'empty');
Route::get('/serialization')->controller(\App\Controllers\BenchmarkController::class, 'serialize');
Route::post('/deserialization')->controller(\App\Controllers\BenchmarkController::class, 'deserialize');
Route::post('/upload')->controller(\App\Controllers\BenchmarkController::class, 'upload');
