<?php

namespace App\Providers;

use Illuminate\Cache\RateLimiting\Limit;
use Illuminate\Http\Request;
use Illuminate\Support\Facades\RateLimiter;
use Illuminate\Support\ServiceProvider;
use Illuminate\Support\Str;

class AppServiceProvider extends ServiceProvider
{
    /**
     * Register any application services.
     */
    public function register(): void
    {
        //
    }

    /**
     * Bootstrap any application services.
     */
    public function boot(): void
    {
        // 管理者ログインの試行回数制限。
        // - 同じメールアドレス × 同じ IP: 1 分 5 回
        // - 同じメールアドレス（IP を問わない）: 1 分 20 回
        //   TRUSTED_PROXIES=* の環境では X-Forwarded-For で IP を偽れるため、こちらで総当たりを止める。
        RateLimiter::for('admin-login', function (Request $request) {
            $email = Str::lower((string) $request->input('email'));

            return [
                Limit::perMinute(5)->by('admin-login:'.$email.'|'.$request->ip()),
                Limit::perMinute(20)->by('admin-login-email:'.$email),
            ];
        });
    }
}
