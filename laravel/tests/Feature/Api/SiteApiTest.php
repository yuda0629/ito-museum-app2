<?php

namespace Tests\Feature\Api;

use App\Models\Site;
use Illuminate\Foundation\Testing\RefreshDatabase;
use PHPUnit\Framework\Attributes\DataProvider;
use Tests\TestCase;

class SiteApiTest extends TestCase
{
    use RefreshDatabase;

    public function test_index_returns_paginated_sites_with_meta_and_links(): void
    {
        Site::factory()->count(12)->create();

        $this->getJson('/api/v1/sites')
            ->assertOk()
            ->assertJsonCount(10, 'data')
            ->assertJsonPath('meta.total', 12)
            ->assertJsonPath('meta.per_page', 10)
            ->assertJsonPath('meta.current_page', 1)
            ->assertJsonPath('meta.last_page', 2)
            ->assertJsonStructure([
                'data' => [['id', 'name', 'type', 'period', 'period_group', 'description',
                    'location' => ['lat', 'lng'], 'marker_color', 'links' => ['self', 'web']]],
                'links' => ['first', 'last', 'prev', 'next'],
                'meta',
            ]);
    }

    public function test_index_returns_json_even_without_accept_header(): void
    {
        Site::factory()->create();

        $this->get('/api/v1/sites')
            ->assertOk()
            ->assertHeader('Content-Type', 'application/json');
    }

    public function test_index_filters_by_keyword_type_and_period_group(): void
    {
        Site::factory()->create(['name' => '平原遺跡', 'type' => '王墓', 'period_group' => '弥生時代']);
        Site::factory()->create(['name' => '銚子塚古墳', 'type' => '古墳', 'period_group' => '古墳時代']);
        Site::factory()->create(['name' => '潤地頭給遺跡', 'type' => '集落', 'period_group' => '弥生時代']);

        $this->getJson('/api/v1/sites?q=平原')
            ->assertJsonCount(1, 'data')->assertJsonPath('data.0.name', '平原遺跡');
        $this->getJson('/api/v1/sites?type=古墳')
            ->assertJsonCount(1, 'data')->assertJsonPath('data.0.name', '銚子塚古墳');
        $this->getJson('/api/v1/sites?period_group=弥生時代&type=集落')
            ->assertJsonCount(1, 'data')->assertJsonPath('data.0.name', '潤地頭給遺跡');
    }

    public function test_index_respects_per_page_and_keeps_filters_in_links(): void
    {
        Site::factory()->count(5)->create(['type' => '集落']);

        $response = $this->getJson('/api/v1/sites?type=集落&per_page=2')
            ->assertOk()
            ->assertJsonCount(2, 'data')
            ->assertJsonPath('meta.last_page', 3);

        $next = $response->json('links.next');
        $this->assertStringContainsString('per_page=2', $next);
        $this->assertStringContainsString('type=', $next);
        $this->assertStringContainsString('page=2', $next);
    }

    public function test_index_page_beyond_last_returns_empty_data_not_redirect(): void
    {
        Site::factory()->count(3)->create();

        $this->getJson('/api/v1/sites?page=99')
            ->assertOk()
            ->assertJsonCount(0, 'data')
            ->assertJsonPath('meta.total', 3);
    }

    public static function invalidQueries(): array
    {
        return [
            'per_page が数字でない' => ['per_page=abc', 'per_page'],
            'per_page が上限超え' => ['per_page=51', 'per_page'],
            'per_page が 0' => ['per_page=0', 'per_page'],
            'page が 0' => ['page=0', 'page'],
            'q が配列' => ['q[]=x', 'q'],
            'type が配列' => ['type[]=x', 'type'],
            'q が長すぎる' => ['q='.str_repeat('あ', 101), 'q'],
            'page が巨大（オフセット計算があふれる）' => ['page=9223372036854775807', 'page'],
            'page が上限超え' => ['page=1000001', 'page'],
            'per_page が小数' => ['per_page=10.5', 'per_page'],
            'page が指数表記' => ['page=1e3', 'page'],
        ];
    }

    #[DataProvider('invalidQueries')]
    public function test_index_rejects_invalid_query_with_422(string $query, string $field): void
    {
        $this->getJson('/api/v1/sites?'.$query)
            ->assertStatus(422)
            ->assertJsonValidationErrors([$field]);
    }

    public function test_show_returns_site_resource(): void
    {
        $site = Site::factory()->create([
            'name' => '平原遺跡', 'type' => '王墓', 'period' => '弥生後期', 'period_group' => '弥生時代',
            'description' => '巨大墳丘墓で王権中枢', 'lat' => 33.5798, 'lng' => 130.1951,
        ]);

        $this->getJson('/api/v1/sites/'.$site->id)
            ->assertOk()
            ->assertExactJson(['data' => [
                'id' => $site->id,
                'name' => '平原遺跡',
                'type' => '王墓',
                'period' => '弥生後期',
                'period_group' => '弥生時代',
                'description' => '巨大墳丘墓で王権中枢',
                'location' => ['lat' => 33.5798, 'lng' => 130.1951],
                'marker_color' => 'red',
                'links' => [
                    'self' => url('/api/v1/sites/'.$site->id),
                    'web' => url('/sites/'.$site->id),
                ],
            ]]);
    }

    public function test_show_returns_json_404_for_missing_site(): void
    {
        $this->get('/api/v1/sites/999999')
            ->assertNotFound()
            ->assertHeader('Content-Type', 'application/json')
            ->assertJsonStructure(['message']);
    }

    public function test_japanese_text_and_urls_are_not_escaped_in_json(): void
    {
        $site = Site::factory()->create(['name' => '平原遺跡']);

        foreach (['/api/v1/sites', '/api/v1/sites/'.$site->id] as $uri) {
            $body = $this->getJson($uri)->assertOk()->getContent();

            $this->assertStringContainsString('"name":"平原遺跡"', $body);
            // APP_URL は環境ごとに違う（開発は http://localhost、.env.example は :8000）ので url() で組み立てる。
            $this->assertStringContainsString('"web":"'.url('/sites/'.$site->id).'"', $body);
        }
    }

    public function test_api_is_rate_limited_to_60_requests_per_minute(): void
    {
        $this->getJson('/api/v1/sites')
            ->assertOk()
            ->assertHeader('X-RateLimit-Limit', '60');
    }
}
