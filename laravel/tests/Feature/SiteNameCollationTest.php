<?php

namespace Tests\Feature;

use App\Models\Site;
use Illuminate\Foundation\Testing\RefreshDatabase;
use PHPUnit\Framework\Attributes\DataProvider;
use Tests\TestCase;

class SiteNameCollationTest extends TestCase
{
    use RefreshDatabase;

    /** 照合順序 utf8mb4_unicode_ci では同一視されてしまう遺跡名の組。 */
    public static function distinctNames(): array
    {
        return [
            '濁点の有無' => ['はら遺跡', 'ばら遺跡'],
            'ひらがなとカタカナ' => ['あまつか遺跡', 'アマツカ遺跡'],
            '全角と半角カナ' => ['アマツカ遺跡', 'ｱﾏﾂｶ遺跡'],
        ];
    }

    #[DataProvider('distinctNames')]
    public function test_names_differing_only_by_kana_form_are_stored_as_separate_sites(string $a, string $b): void
    {
        Site::factory()->create(['name' => $a]);
        Site::factory()->create(['name' => $b]);

        $this->assertSame(2, Site::count());
    }

    #[DataProvider('distinctNames')]
    public function test_upsert_by_name_does_not_overwrite_a_different_site(string $a, string $b): void
    {
        $row = fn (string $name, string $type) => [
            'name' => $name, 'lat' => 33.5, 'lng' => 130.2, 'type' => $type,
            'period' => '弥生時代', 'description' => '説明', 'period_group' => '弥生時代',
        ];

        Site::upsert([$row($a, '王墓'), $row($b, '集落')], ['name'], ['type']);

        $this->assertSame('王墓', Site::where('name', $a)->value('type'));
        $this->assertSame('集落', Site::where('name', $b)->value('type'));
    }
}
