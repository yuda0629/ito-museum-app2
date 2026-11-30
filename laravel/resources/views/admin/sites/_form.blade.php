@php
    $fields = [
        'name' => ['遺跡名', 'text'],
        'type' => ['種類（例: 王墓・集落・古墳）', 'text'],
        'period' => ['時代（例: 弥生後期）', 'text'],
        'period_group' => ['時代区分（例: 弥生時代・古墳時代・その他）', 'text'],
        'lat' => ['緯度（-90〜90）', 'number'],
        'lng' => ['経度（-180〜180）', 'number'],
    ];
@endphp

@csrf

<div class="grid gap-4 sm:grid-cols-2">
    @foreach ($fields as $field => [$label, $type])
        <div @class(['sm:col-span-2' => $field === 'name'])>
            <label for="{{ $field }}" class="mb-1 block text-sm font-medium">{{ $label }}</label>
            <input id="{{ $field }}" name="{{ $field }}" type="{{ $type }}" value="{{ old($field, $site->{$field}) }}" required
                   @if ($type === 'number') step="any" @endif
                   class="w-full rounded-md border border-stone-300 px-3 py-2 text-sm focus:border-amber-600 focus:outline-none">
            @error($field)
                <p class="mt-1 text-sm text-red-700">{{ $message }}</p>
            @enderror
        </div>
    @endforeach

    <div class="sm:col-span-2">
        <label for="description" class="mb-1 block text-sm font-medium">説明（1000 文字まで）</label>
        <textarea id="description" name="description" rows="4" required
                  class="w-full rounded-md border border-stone-300 px-3 py-2 text-sm focus:border-amber-600 focus:outline-none">{{ old('description', $site->description) }}</textarea>
        @error('description')
            <p class="mt-1 text-sm text-red-700">{{ $message }}</p>
        @enderror
    </div>
</div>

<div class="mt-6 flex gap-2">
    <button type="submit" class="rounded-md bg-amber-700 px-4 py-2 text-sm font-medium text-white hover:bg-amber-800">保存</button>
    <a href="{{ route('admin.sites.index') }}" class="rounded-md border border-stone-300 bg-white px-4 py-2 text-sm hover:bg-stone-50">キャンセル</a>
</div>
