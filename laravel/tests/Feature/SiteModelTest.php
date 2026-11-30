<?php

namespace Tests\Feature;

use App\Models\Site;
use Illuminate\Foundation\Testing\RefreshDatabase;
use PHPUnit\Framework\Attributes\DataProvider;
use Tests\TestCase;

class SiteModelTest extends TestCase
{
    use RefreshDatabase;

    public static function markerColors(): array
    {
        return [
            '王墓' => ['王墓', 'red'],
            '古墳は墳を含むので王墓色' => ['古墳', 'red'],
            '首長墓' => ['首長墓', 'orange'],
            '集落' => ['集落', 'blue'],
            '祭祀' => ['祭祀', 'purple'],
            '寺社' => ['寺社', 'pink'],
            '工房' => ['工房', 'cadetblue'],
            '港湾' => ['港湾', 'lightblue'],
            '行政拠点' => ['行政拠点', 'darkgreen'],
            '防衛施設' => ['防衛施設', 'gray'],
            '該当なしは既定色' => ['王権拠点', 'green'],
        ];
    }

    #[DataProvider('markerColors')]
    public function test_marker_color_follows_python_rules(string $type, string $color): void
    {
        $this->assertSame($color, (new Site(['type' => $type]))->marker_color);
    }

    public function test_keyword_matches_name_type_period_and_description(): void
    {
        Site::factory()->create(['name' => '平原遺跡', 'type' => '王墓', 'period' => '弥生後期', 'description' => '巨大墳丘墓']);
        Site::factory()->create(['name' => '三雲南小路遺跡', 'type' => '集落', 'period' => '弥生中期', 'description' => '中心集落']);

        $this->assertSame(['平原遺跡'], Site::keyword('平原')->pluck('name')->all());
        $this->assertSame(['平原遺跡'], Site::keyword('王墓')->pluck('name')->all());
        $this->assertSame(['三雲南小路遺跡'], Site::keyword('中期')->pluck('name')->all());
        $this->assertSame(['平原遺跡'], Site::keyword('墳丘')->pluck('name')->all());
        $this->assertSame(2, Site::keyword(null)->count());
        $this->assertSame(2, Site::keyword('')->count());
    }

    public function test_keyword_escapes_like_wildcards(): void
    {
        Site::factory()->create(['name' => '平原遺跡']);
        Site::factory()->create(['name' => '三雲南小路遺跡']);

        $this->assertSame(0, Site::keyword('%')->count());
        $this->assertSame(0, Site::keyword('_')->count());
    }

    public function test_keyword_finds_names_containing_like_wildcards_literally(): void
    {
        Site::factory()->create(['name' => '100%遺跡']);
        Site::factory()->create(['name' => '1000遺跡']);
        Site::factory()->create(['name' => 'A_B遺跡']);
        Site::factory()->create(['name' => 'AXB遺跡']);

        $this->assertSame(['100%遺跡'], Site::keyword('100%')->pluck('name')->all());
        $this->assertSame(['A_B遺跡'], Site::keyword('A_B')->pluck('name')->all());
    }

    public function test_of_type_and_of_period_group_match_exactly(): void
    {
        Site::factory()->create(['name' => 'A', 'type' => '王墓', 'period_group' => '弥生時代']);
        Site::factory()->create(['name' => 'B', 'type' => '首長墓', 'period_group' => '古墳時代']);

        $this->assertSame(['A'], Site::ofType('王墓')->pluck('name')->all());
        $this->assertSame(['B'], Site::ofPeriodGroup('古墳時代')->pluck('name')->all());
        $this->assertSame(2, Site::ofType(null)->ofPeriodGroup('')->count());
    }

    public function test_options_are_distinct_and_sorted(): void
    {
        Site::factory()->create(['name' => 'A', 'type' => '集落', 'period_group' => '弥生時代']);
        Site::factory()->create(['name' => 'B', 'type' => '王墓', 'period_group' => '古墳時代']);
        Site::factory()->create(['name' => 'C', 'type' => '集落', 'period_group' => '弥生時代']);

        $this->assertEqualsCanonicalizing(['王墓', '集落'], Site::typeOptions());
        $this->assertCount(2, Site::periodGroupOptions());
        $this->assertSame(Site::typeOptions(), collect(Site::typeOptions())->sort()->values()->all());
    }
}
