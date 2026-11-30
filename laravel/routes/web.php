<?php

use App\Http\Controllers\SiteController;
use Illuminate\Support\Facades\Route;

Route::redirect('/', '/sites')->name('home');

Route::resource('sites', SiteController::class)->only(['index', 'show']);
