<?php

use Illuminate\Support\Facades\Route;

Route::get('/', fn (): string => '');
Route::get('/user/{id}', fn (string $id): string => $id);
Route::post('/user', fn (): string => '');
