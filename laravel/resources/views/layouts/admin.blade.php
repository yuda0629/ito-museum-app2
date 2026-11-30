<!DOCTYPE html>
<html lang="ja">
<head>
    <meta charset="utf-8">
    <meta name="viewport" content="width=device-width, initial-scale=1">
    <meta name="robots" content="noindex">
    <title>@yield('title', '管理画面') | 伊都国遺跡デジタルアーカイブ</title>
    @vite(['resources/css/app.css'])
</head>
<body class="min-h-screen bg-stone-100 text-stone-800 antialiased">
    <header class="border-b border-stone-300 bg-stone-900 text-white">
        <div class="mx-auto flex max-w-5xl items-center justify-between px-4 py-3">
            <a href="{{ auth()->check() ? route('admin.sites.index') : route('admin.login') }}" class="font-semibold">
                伊都国遺跡デジタルアーカイブ <span class="ml-2 rounded bg-amber-600 px-2 py-0.5 text-xs">管理画面</span>
            </a>
            <div class="flex items-center gap-4 text-sm">
                <a href="{{ route('sites.index') }}" class="text-stone-300 hover:text-white">公開ページを見る</a>
                @auth
                    <span class="text-stone-400">{{ auth()->user()->name }}</span>
                    <form method="POST" action="{{ route('admin.logout') }}">
                        @csrf
                        <button type="submit" class="rounded border border-stone-500 px-3 py-1 hover:bg-stone-700">ログアウト</button>
                    </form>
                @endauth
            </div>
        </div>
    </header>

    <main class="mx-auto max-w-5xl px-4 py-8">
        @if (session('status'))
            <p class="mb-6 rounded-md border border-green-300 bg-green-50 px-4 py-3 text-sm text-green-800" role="status">
                {{ session('status') }}
            </p>
        @endif

        @yield('content')
    </main>
</body>
</html>
