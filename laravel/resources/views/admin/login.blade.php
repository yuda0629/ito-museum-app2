@extends('layouts.admin')

@section('title', '管理者ログイン')

@section('content')
    <div class="mx-auto max-w-sm rounded-lg border border-stone-200 bg-white p-6 shadow-sm">
        <h1 class="mb-6 text-xl font-bold text-stone-900">管理者ログイン</h1>

        <form method="POST" action="{{ route('admin.login.store') }}" class="space-y-4">
            @csrf

            <div>
                <label for="email" class="mb-1 block text-sm font-medium">メールアドレス</label>
                <input id="email" type="email" name="email" value="{{ old('email') }}" required autofocus autocomplete="username"
                       class="w-full rounded-md border border-stone-300 px-3 py-2 text-sm focus:border-amber-600 focus:outline-none">
                @error('email')
                    <p class="mt-1 text-sm text-red-700">{{ $message }}</p>
                @enderror
            </div>

            <div>
                <label for="password" class="mb-1 block text-sm font-medium">パスワード</label>
                <input id="password" type="password" name="password" required autocomplete="current-password"
                       class="w-full rounded-md border border-stone-300 px-3 py-2 text-sm focus:border-amber-600 focus:outline-none">
                @error('password')
                    <p class="mt-1 text-sm text-red-700">{{ $message }}</p>
                @enderror
            </div>

            <label class="flex items-center gap-2 text-sm">
                <input type="checkbox" name="remember" value="1"> ログイン状態を保持する
            </label>

            <button type="submit" class="w-full rounded-md bg-amber-700 px-4 py-2 text-sm font-medium text-white hover:bg-amber-800">
                ログイン
            </button>
        </form>
    </div>
@endsection
