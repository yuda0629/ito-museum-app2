<!DOCTYPE html>
<html lang="ja">
<head>
    <meta charset="utf-8">
    <meta name="viewport" content="width=device-width, initial-scale=1">
    <title>@yield('title', '遺跡一覧') | 伊都国遺跡デジタルアーカイブ</title>
    @vite(['resources/css/app.css', 'resources/js/app.js'])
</head>
<body class="min-h-screen bg-stone-50 text-stone-800 antialiased">
    <header class="border-b border-stone-200 bg-white">
        <div class="mx-auto flex max-w-5xl items-center justify-between px-4 py-4">
            <a href="{{ route('sites.index') }}" class="text-lg font-semibold tracking-wide text-stone-900">
                伊都国遺跡デジタルアーカイブ
            </a>
            <span class="text-xs text-stone-500">福岡県糸島市</span>
        </div>
    </header>

    <main class="mx-auto max-w-5xl px-4 py-8">
        @yield('content')
    </main>

    <footer class="mx-auto max-w-5xl px-4 pb-8 text-xs text-stone-500">
        データ出典: 福岡県オープンデータ・糸島市オープンデータ / 地図: &copy; OpenStreetMap contributors
    </footer>
</body>
</html>
