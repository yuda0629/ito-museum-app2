@extends('layouts.admin')

@section('title', '遺跡の新規登録')

@section('content')
    <h1 class="mb-6 text-2xl font-bold text-stone-900">遺跡の新規登録</h1>

    <form method="POST" action="{{ route('admin.sites.store') }}" class="rounded-lg border border-stone-200 bg-white p-6">
        @include('admin.sites._form')
    </form>
@endsection
