<?php

namespace App\Http\Resources;

use App\Models\Site;
use Illuminate\Http\Request;
use Illuminate\Http\Resources\Json\JsonResource;

/**
 * @mixin Site
 */
class SiteResource extends JsonResource
{
    /** 日本語と URL をエスケープせずに出力する（一覧のコレクションにも適用される）。 */
    public function jsonOptions(): int
    {
        return JSON_UNESCAPED_UNICODE | JSON_UNESCAPED_SLASHES;
    }

    /** @return array<string, mixed> */
    public function toArray(Request $request): array
    {
        return [
            'id' => $this->id,
            'name' => $this->name,
            'type' => $this->type,
            'period' => $this->period,
            'period_group' => $this->period_group,
            'description' => $this->description,
            'location' => [
                'lat' => $this->lat,
                'lng' => $this->lng,
            ],
            'marker_color' => $this->marker_color,
            'links' => [
                'self' => route('api.v1.sites.show', $this->resource),
                'web' => route('sites.show', $this->resource),
            ],
        ];
    }
}
