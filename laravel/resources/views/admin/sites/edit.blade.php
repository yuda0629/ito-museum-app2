@extends('layouts.admin')

@section('title', '遺跡の編集')

@section('content')
    <h1 class="mb-6 text-2xl font-bold text-stone-900">遺跡の編集</h1>

    <form method="POST" action="{{ route('admin.sites.update', $site) }}" class="rounded-lg border border-stone-200 bg-white p-6">
        @method('PUT')
        @include('admin.sites._form')
    </form>
@endsection
