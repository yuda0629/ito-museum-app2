@extends('layouts.admin')

@section('title', '遺跡の管理')

@section('content')
    <div class="mb-6 flex items-center justify-between">
        <h1 class="text-2xl font-bold text-stone-900">遺跡の管理</h1>
        <a href="{{ route('admin.sites.create') }}" class="rounded-md bg-amber-700 px-4 py-2 text-sm font-medium text-white hover:bg-amber-800">
            新規登録
        </a>
    </div>

    <form method="GET" action="{{ route('admin.sites.index') }}" class="mb-4 flex gap-2">
        <label class="sr-only" for="q">キーワード</label>
        <input id="q" type="search" name="q" value="{{ $q }}" placeholder="遺跡名・種類・時代・説明で検索"
               class="w-full max-w-md rounded-md border border-stone-300 px-3 py-2 text-sm">
        <button type="submit" class="rounded-md border border-stone-300 bg-white px-4 py-2 text-sm hover:bg-stone-50">検索</button>
    </form>

    <p class="mb-2 text-sm text-stone-600">{{ $sites->total() }} 件</p>

    <div class="overflow-hidden rounded-lg border border-stone-200 bg-white">
        <table class="w-full text-left text-sm">
            <thead class="bg-stone-50 text-stone-600">
                <tr>
                    <th class="px-4 py-2 font-medium">ID</th>
                    <th class="px-4 py-2 font-medium">遺跡名</th>
                    <th class="px-4 py-2 font-medium">種類</th>
                    <th class="px-4 py-2 font-medium">時代</th>
                    <th class="px-4 py-2 font-medium"><span class="sr-only">操作</span></th>
                </tr>
            </thead>
            <tbody class="divide-y divide-stone-100">
                @forelse ($sites as $site)
                    <tr>
                        <td class="px-4 py-2 text-stone-500">{{ $site->id }}</td>
                        <td class="px-4 py-2 font-medium">{{ $site->name }}</td>
                        <td class="px-4 py-2">{{ $site->type }}</td>
                        <td class="px-4 py-2">{{ $site->period }}</td>
                        <td class="px-4 py-2">
                            <div class="flex justify-end gap-2">
                                <a href="{{ route('admin.sites.edit', $site) }}" class="rounded border border-stone-300 px-3 py-1 hover:bg-stone-50">編集</a>
                                <form method="POST" action="{{ route('admin.sites.destroy', $site) }}"
                                      onsubmit="return confirm(@js('「'.$site->name.'」を削除します。元に戻せません。よろしいですか？'))">
                                    @csrf
                                    @method('DELETE')
                                    <button type="submit" class="rounded border border-red-300 px-3 py-1 text-red-700 hover:bg-red-50">削除</button>
                                </form>
                            </div>
                        </td>
                    </tr>
                @empty
                    <tr>
                        <td colspan="5" class="px-4 py-8 text-center text-stone-500">該当する遺跡はありません</td>
                    </tr>
                @endforelse
            </tbody>
        </table>
    </div>

    <div class="mt-4">{{ $sites->links() }}</div>
@endsection
