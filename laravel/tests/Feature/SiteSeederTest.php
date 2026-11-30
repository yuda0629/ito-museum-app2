<?php

namespace Tests\Feature;

use App\Models\Site;
use Database\Seeders\SiteSeeder;
use Illuminate\Foundation\Testing\RefreshDatabase;
use Tests\TestCase;

class SiteSeederTest extends TestCase
{
    use RefreshDatabase;

    public function test_seeder_imports_all_27_sites_without_bom(): void
    {
        $this->seed(SiteSeeder::class);

        $this->assertSame(27, Site::count());
        $this->assertTrue(Site::where('name', '三雲南小路遺跡')->exists());
    }

    public function test_seeder_is_idempotent(): void
    {
        $this->seed(SiteSeeder::class);
        $this->seed(SiteSeeder::class);

        $this->assertSame(27, Site::count());
    }

    public function test_seeder_maps_columns(): void
    {
        $this->seed(SiteSeeder::class);

        $site = Site::where('name', '三雲南小路遺跡')->firstOrFail();

        $this->assertSame(['王墓', '弥生後期', '弥生時代'], [$site->type, $site->period, $site->period_group]);
        $this->assertEqualsWithDelta(33.5749, $site->lat, 1e-6);
        $this->assertEqualsWithDelta(130.1998, $site->lng, 1e-6);
        $this->assertSame('伊都国王墓クラスの中心的遺跡', $site->description);
    }
}
