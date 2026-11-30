@extends('layouts.app')

@section('title', $site->name)

@section('content')
    <a href="{{ route('sites.index') }}" class="mb-4 inline-block text-sm text-amber-800 hover:underline">&larr; 遺跡一覧に戻る</a>

    <h1 class="mb-6 flex items-center gap-3 text-2xl font-bold text-stone-900">
        <span class="inline-block size-3 rounded-full" style="background-color: {{ $site->marker_color }}"></span>
        {{ $site->name }}
    </h1>

    <div class="grid gap-6 md:grid-cols-2">
        <dl class="grid grid-cols-[6rem_1fr] gap-x-4 gap-y-3 rounded-lg border border-stone-200 bg-white p-5 text-sm">
            <dt class="text-stone-500">種類</dt>
            <dd>{{ $site->type }}</dd>
            <dt class="text-stone-500">時代</dt>
            <dd>{{ $site->period }}</dd>
            <dt class="text-stone-500">時代区分</dt>
            <dd>{{ $site->period_group }}</dd>
            <dt class="text-stone-500">説明</dt>
            <dd>{{ $site->description }}</dd>
            <dt class="text-stone-500">緯度</dt>
            <dd>{{ $site->lat }}</dd>
            <dt class="text-stone-500">経度</dt>
            <dd>{{ $site->lng }}</dd>
        </dl>

        <div id="site-map" class="site-map site-map--small rounded-lg border border-stone-200"
             data-sites='@json($mapSites)'></div>
    </div>
@endsection
