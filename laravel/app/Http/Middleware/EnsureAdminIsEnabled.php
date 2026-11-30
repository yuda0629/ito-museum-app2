<?php

namespace App\Http\Middleware;

use Closure;
use Illuminate\Http\Request;
use Symfony\Component\HttpFoundation\Response;

/** 管理画面が無効な環境では、/admin 以下を存在しないもの（404）として扱う。 */
class EnsureAdminIsEnabled
{
    public function handle(Request $request, Closure $next): Response
    {
        abort_unless(config('admin.enabled'), 404);

        return $next($request);
    }
}
