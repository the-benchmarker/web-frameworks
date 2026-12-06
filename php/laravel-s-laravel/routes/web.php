<?php

use Illuminate\Support\Facades\Route;

Route::get('/', fn () => '');
Route::get('/user/{id}', fn (string $id) => $id);
Route::post('/user', fn () => '');
