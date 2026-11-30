@extends('layouts.app')

@section('title', '遺跡一覧')

@section('content')
    <h1 class="mb-6 text-2xl font-bold text-stone-900">遺跡一覧</h1>

    <form method="GET" action="{{ route('sites.index') }}"
          class="mb-6 grid gap-3 rounded-lg border border-stone-200 bg-white p-4 sm:grid-cols-[1fr_auto_auto_auto]">
        <label class="sr-only" for="q">キーワード</label>
        <input id="q" type="search" name="q" value="{{ $filters['q'] }}"
               placeholder="遺跡名・種類・時代・説明で検索"
               class="rounded-md border border-stone-300 px-3 py-2 text-sm focus:border-amber-600 focus:outline-none">

        <label class="sr-only" for="type">種類</label>
        <select id="type" name="type" class="rounded-md border border-stone-300 px-3 py-2 text-sm">
            <option value="">すべての種類</option>
            @foreach ($types as $type)
                <option value="{{ $type }}" @selected($filters['type'] === $type)>{{ $type }}</option>
            @endforeach
        </select>

        <label class="sr-only" for="period_group">時代</label>
        <select id="period_group" name="period_group" class="rounded-md border border-stone-300 px-3 py-2 text-sm">
            <option value="">すべての時代</option>
            @foreach ($periodGroups as $periodGroup)
                <option value="{{ $periodGroup }}" @selected($filters['period_group'] === $periodGroup)>{{ $periodGroup }}</option>
            @endforeach
        </select>

        <div class="flex gap-2">
            <button type="submit" class="rounded-md bg-amber-700 px-4 py-2 text-sm font-medium text-white hover:bg-amber-800">
                検索
            </button>
            <a href="{{ route('sites.index') }}" class="rounded-md border border-stone-300 px-4 py-2 text-sm hover:bg-stone-100">
                クリア
            </a>
        </div>
    </form>

    <div id="site-map" class="site-map mb-6 rounded-lg border border-stone-200"
         data-sites='@json($mapSites)'></div>

    <p class="mb-2 text-sm text-stone-600">{{ $sites->total() }} 件</p>

    @if ($sites->isEmpty())
        <p class="rounded-lg border border-dashed border-stone-300 bg-white p-8 text-center text-stone-500">
            該当する遺跡はありません
        </p>
    @else
        <div class="overflow-hidden rounded-lg border border-stone-200 bg-white">
            <table class="w-full text-left text-sm">
                <thead class="bg-stone-100 text-stone-600">
                    <tr>
                        <th class="px-4 py-2 font-medium">遺跡名</th>
                        <th class="px-4 py-2 font-medium">種類</th>
                        <th class="px-4 py-2 font-medium">時代</th>
                    </tr>
                </thead>
                <tbody class="divide-y divide-stone-100">
                    @foreach ($sites as $site)
                        <tr class="hover:bg-amber-50">
                            <td class="px-4 py-2">
                                <span class="mr-2 inline-block size-2.5 rounded-full" style="background-color: {{ $site->marker_color }}"></span>
                                <a href="{{ route('sites.show', $site) }}" class="font-medium text-amber-800 hover:underline">{{ $site->name }}</a>
                            </td>
                            <td class="px-4 py-2">{{ $site->type }}</td>
                            <td class="px-4 py-2">{{ $site->period }}</td>
                        </tr>
                    @endforeach
                </tbody>
            </table>
        </div>

        <div class="mt-4">
            {{ $sites->links() }}
        </div>
    @endif
@endsection
