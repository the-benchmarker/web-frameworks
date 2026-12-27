<?php

use App\Controllers\BenchmarkController;

Route::get('/')->controller(BenchmarkController::class, 'index');
Route::get('/user/{id}')->controller(BenchmarkController::class, 'user');
Route::post('/user')->controller(BenchmarkController::class, 'create');
Route::get('/serialization')->controller(BenchmarkController::class, 'serialization');
Route::post('/deserialization')->controller(BenchmarkController::class, 'deserialization');
Route::post('/upload')->controller(BenchmarkController::class, 'upload');
