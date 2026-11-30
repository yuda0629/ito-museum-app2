<?php

namespace Tests\Feature;

use App\Models\Site;
use Illuminate\Foundation\Testing\RefreshDatabase;
use Tests\TestCase;

class SitePageTest extends TestCase
{
    use RefreshDatabase;

    protected function setUp(): void
    {
        parent::setUp();

        $this->withoutVite();
    }

    public function test_root_redirects_to_sites_index(): void
    {
        $this->get('/')->assertRedirect(route('sites.index'));
    }

    public function test_index_lists_sites(): void
    {
        Site::factory()->create(['name' => '平原遺跡']);
        Site::factory()->create(['name' => '三雲南小路遺跡']);

        $this->get(route('sites.index'))
            ->assertOk()
            ->assertSee('平原遺跡')
            ->assertSee('三雲南小路遺跡')
            ->assertSee('2 件');
    }

    public function test_index_filters_by_keyword(): void
    {
        Site::factory()->create(['name' => '平原遺跡']);
        Site::factory()->create(['name' => '三雲南小路遺跡']);

        $this->get(route('sites.index', ['q' => '平原']))
            ->assertOk()
            ->assertSee('平原遺跡')
            ->assertDontSee('三雲南小路遺跡');
    }

    public function test_index_filters_by_type_and_period_group(): void
    {
        Site::factory()->create(['name' => '平原遺跡', 'type' => '王墓', 'period_group' => '弥生時代']);
        Site::factory()->create(['name' => '銚子塚古墳', 'type' => '古墳', 'period_group' => '古墳時代']);
        Site::factory()->create(['name' => '潤地頭給遺跡', 'type' => '集落', 'period_group' => '弥生時代']);

        $this->get(route('sites.index', ['type' => '王墓']))
            ->assertSee('平原遺跡')
            ->assertDontSee('銚子塚古墳')
            ->assertDontSee('潤地頭給遺跡');

        $this->get(route('sites.index', ['period_group' => '古墳時代']))
            ->assertSee('銚子塚古墳')
            ->assertDontSee('平原遺跡')
            ->assertDontSee('潤地頭給遺跡');
    }

    public function test_index_map_data_contains_all_filtered_sites_not_just_page(): void
    {
        Site::factory()->count(12)->create();

        $response = $this->get(route('sites.index'))->assertOk();

        $this->assertCount(10, $response->viewData('sites'));
        $this->assertCount(12, $response->viewData('mapSites'));
        $this->assertSame(
            ['id', 'name', 'type', 'period', 'lat', 'lng', 'color', 'url'],
            array_keys($response->viewData('mapSites')[0]),
        );
    }

    public function test_index_paginates_10_and_keeps_query(): void
    {
        Site::factory()->count(12)->create(['type' => '集落']);

        $this->get(route('sites.index', ['type' => '集落']))
            ->assertOk()
            ->assertSee('type=%E9%9B%86%E8%90%BD&amp;page=2', false);
    }

    public function test_index_redirects_page_beyond_last_to_last_page_keeping_query(): void
    {
        Site::factory()->count(12)->create(['type' => '集落']);

        $this->get(route('sites.index', ['type' => '集落', 'page' => 99]))
            ->assertRedirect(route('sites.index', ['type' => '集落', 'page' => 2]));
    }

    public function test_index_redirects_page_beyond_last_to_first_page_when_no_results(): void
    {
        Site::factory()->create(['name' => '平原遺跡']);

        $this->get(route('sites.index', ['q' => '存在しない遺跡', 'page' => 3]))
            ->assertRedirect(route('sites.index', ['q' => '存在しない遺跡', 'page' => 1]));
    }

    public function test_index_last_page_itself_is_not_redirected(): void
    {
        Site::factory()->count(12)->create();

        $this->get(route('sites.index', ['page' => 2]))
            ->assertOk()
            ->assertSee('12 件');
    }

    public function test_index_shows_empty_message(): void
    {
        Site::factory()->create(['name' => '平原遺跡']);

        $this->get(route('sites.index', ['q' => '存在しない遺跡']))
            ->assertOk()
            ->assertSee('該当する遺跡はありません');
    }

    public function test_index_unknown_type_returns_empty_not_error(): void
    {
        Site::factory()->create(['name' => '平原遺跡']);

        $this->get(route('sites.index', ['type' => '不明な種類']))
            ->assertOk()
            ->assertSee('該当する遺跡はありません');
    }

    public function test_index_ignores_array_query_values(): void
    {
        Site::factory()->create(['name' => '平原遺跡']);

        $this->get('/sites?q[]=x&type[]=y')
            ->assertOk()
            ->assertSee('平原遺跡');
    }

    public function test_show_displays_site(): void
    {
        $site = Site::factory()->create([
            'name' => '平原遺跡',
            'type' => '王墓',
            'period' => '弥生後期',
            'description' => '巨大墳丘墓で王権中枢',
            'lat' => 33.5798,
            'lng' => 130.1951,
        ]);

        $this->get(route('sites.show', $site))
            ->assertOk()
            ->assertSee('平原遺跡')
            ->assertSee('王墓')
            ->assertSee('弥生後期')
            ->assertSee('巨大墳丘墓で王権中枢')
            ->assertSee('33.5798')
            ->assertSee('130.1951');
    }

    public function test_links_use_https_behind_a_tls_terminating_proxy(): void
    {
        $site = Site::factory()->create();

        $this->withHeaders(['X-Forwarded-Proto' => 'https', 'X-Forwarded-Port' => '443'])
            ->get(route('sites.index'))
            ->assertOk()
            ->assertSee('https:\/\/localhost\/sites\/'.$site->id, false)
            ->assertDontSee('http:\/\/localhost\/sites\/'.$site->id, false);
    }

    public function test_show_returns_404_for_missing(): void
    {
        $this->get('/sites/999999')->assertNotFound();
    }
}
