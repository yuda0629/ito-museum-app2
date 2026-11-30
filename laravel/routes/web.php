<?php

use App\Http\Controllers\Admin\LoginController;
use App\Http\Controllers\Admin\SiteController as AdminSiteController;
use App\Http\Controllers\SiteController;
use Illuminate\Support\Facades\Route;

Route::redirect('/', '/sites')->name('home');

Route::resource('sites', SiteController::class)->only(['index', 'show']);

/*
| 管理画面（ADMIN_ENABLED=false の環境では 404）
*/
Route::prefix('admin')->name('admin.')->middleware('admin.enabled')->group(function () {
    Route::middleware('guest')->group(function () {
        Route::get('login', [LoginController::class, 'create'])->name('login');
        Route::post('login', [LoginController::class, 'store'])->middleware('throttle:admin-login')->name('login.store');
    });

    Route::middleware(['auth', 'auth.session', 'admin'])->group(function () {
        Route::post('logout', [LoginController::class, 'destroy'])->name('logout');
        Route::resource('sites', AdminSiteController::class)->except(['show']);
    });
});
