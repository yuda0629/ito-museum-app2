<?php

namespace App\Http\Requests\Admin;

use App\Models\Site;
use Illuminate\Foundation\Http\FormRequest;
use Illuminate\Validation\Rule;

/** 管理画面での遺跡の登録・更新。 */
class SiteRequest extends FormRequest
{
    /** @return array<string, list<mixed>> */
    public function rules(): array
    {
        /** @var Site|null $site */
        $site = $this->route('site');

        return [
            'name' => ['required', 'string', 'max:255', Rule::unique('sites', 'name')->ignore($site)],
            'lat' => ['required', 'numeric', 'between:-90,90'],
            'lng' => ['required', 'numeric', 'between:-180,180'],
            'type' => ['required', 'string', 'max:50'],
            'period' => ['required', 'string', 'max:50'],
            'period_group' => ['required', 'string', 'max:50'],
            'description' => ['required', 'string', 'max:1000'],
        ];
    }

    /**
     * 管理画面は日本語なので、使っているルールのメッセージを日本語にする。
     *
     * @return array<string, string>
     */
    public function messages(): array
    {
        return [
            'required' => ':attributeを入力してください。',
            'string' => ':attributeは文字で入力してください。',
            'numeric' => ':attributeは数値で入力してください。',
            'max' => ':attributeは :max 文字以内で入力してください。',
            'between' => ':attributeは :min から :max の間で入力してください。',
            'name.unique' => 'この遺跡名はすでに登録されています。',
        ];
    }

    /** @return array<string, string> */
    public function attributes(): array
    {
        return [
            'name' => '遺跡名',
            'lat' => '緯度',
            'lng' => '経度',
            'type' => '種類',
            'period' => '時代',
            'period_group' => '時代区分',
            'description' => '説明',
        ];
    }
}
