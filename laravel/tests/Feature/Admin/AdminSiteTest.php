<?php

namespace Tests\Feature\Admin;

use App\Models\Site;
use App\Models\User;
use Illuminate\Foundation\Testing\RefreshDatabase;
use PHPUnit\Framework\Attributes\DataProvider;
use Tests\TestCase;

class AdminSiteTest extends TestCase
{
    use RefreshDatabase;

    private User $admin;

    protected function setUp(): void
    {
        parent::setUp();

        $this->withoutVite();
        $this->admin = User::factory()->admin()->create();
    }

    /** @return array<string, mixed> */
    private function validInput(array $overrides = []): array
    {
        return array_merge([
            'name' => '新しい遺跡',
            'lat' => '33.5800',
            'lng' => '130.2000',
            'type' => '集落',
            'period' => '弥生中期',
            'period_group' => '弥生時代',
            'description' => 'テスト用に登録した遺跡',
        ], $overrides);
    }

    public function test_index_lists_sites_with_search(): void
    {
        Site::factory()->create(['name' => '平原遺跡']);
        Site::factory()->create(['name' => '三雲南小路遺跡']);

        $this->actingAs($this->admin)->get('/admin/sites?q=平原')
            ->assertOk()
            ->assertSee('平原遺跡')
            ->assertDontSee('三雲南小路遺跡')
            ->assertSee('新規登録');
    }

    public function test_create_form_is_shown(): void
    {
        $this->actingAs($this->admin)->get('/admin/sites/create')
            ->assertOk()
            ->assertSee('name="name"', false)
            ->assertSee('name="description"', false);
    }

    public function test_admin_can_create_a_site(): void
    {
        $this->actingAs($this->admin)->post('/admin/sites', $this->validInput())
            ->assertRedirect('/admin/sites')
            ->assertSessionHas('status', '「新しい遺跡」を登録しました。');

        $site = Site::where('name', '新しい遺跡')->firstOrFail();
        $this->assertSame('集落', $site->type);
        $this->assertEqualsWithDelta(33.58, $site->lat, 1e-6);
    }

    public static function invalidInputs(): array
    {
        return [
            '名前が空' => [['name' => ''], 'name'],
            '緯度が範囲外' => [['lat' => '91'], 'lat'],
            '経度が数値でない' => [['lng' => 'abc'], 'lng'],
            '種類が空' => [['type' => ''], 'type'],
            '説明が長すぎる' => [['description' => str_repeat('あ', 1001)], 'description'],
        ];
    }

    #[DataProvider('invalidInputs')]
    public function test_create_rejects_invalid_input(array $overrides, string $field): void
    {
        $this->actingAs($this->admin)
            ->from('/admin/sites/create')
            ->post('/admin/sites', $this->validInput($overrides))
            ->assertRedirect('/admin/sites/create')
            ->assertSessionHasErrors($field);

        $this->assertSame(0, Site::count());
    }

    public function test_validation_messages_are_in_japanese(): void
    {
        Site::factory()->create(['name' => '新しい遺跡']);

        $this->actingAs($this->admin)
            ->post('/admin/sites', $this->validInput(['lat' => '95', 'lng' => 'abc', 'type' => '']))
            ->assertSessionHasErrors([
                'lat' => '緯度は -90 から 90 の間で入力してください。',
                'lng' => '経度は数値で入力してください。',
                'type' => '種類を入力してください。',
                'name' => 'この遺跡名はすでに登録されています。',
            ]);
    }

    public function test_create_rejects_duplicate_name(): void
    {
        Site::factory()->create(['name' => '新しい遺跡']);

        $this->actingAs($this->admin)->post('/admin/sites', $this->validInput())
            ->assertSessionHasErrors('name');

        $this->assertSame(1, Site::count());
    }

    public function test_edit_form_shows_current_values(): void
    {
        $site = Site::factory()->create(['name' => '平原遺跡', 'description' => '巨大墳丘墓']);

        $this->actingAs($this->admin)->get("/admin/sites/{$site->id}/edit")
            ->assertOk()
            ->assertSee('value="平原遺跡"', false)
            ->assertSee('巨大墳丘墓');
    }

    public function test_admin_can_update_a_site_keeping_its_own_name(): void
    {
        $site = Site::factory()->create(['name' => '平原遺跡']);

        $this->actingAs($this->admin)
            ->put("/admin/sites/{$site->id}", $this->validInput(['name' => '平原遺跡', 'type' => '王墓']))
            ->assertRedirect('/admin/sites')
            ->assertSessionHas('status', '「平原遺跡」を更新しました。');

        $this->assertSame('王墓', $site->fresh()->type);
    }

    public function test_update_rejects_name_of_another_site(): void
    {
        Site::factory()->create(['name' => '三雲南小路遺跡']);
        $site = Site::factory()->create(['name' => '平原遺跡']);

        $this->actingAs($this->admin)
            ->put("/admin/sites/{$site->id}", $this->validInput(['name' => '三雲南小路遺跡']))
            ->assertSessionHasErrors('name');

        $this->assertSame('平原遺跡', $site->fresh()->name);
    }

    public function test_admin_can_delete_a_site(): void
    {
        $site = Site::factory()->create(['name' => '平原遺跡']);

        $this->actingAs($this->admin)->delete("/admin/sites/{$site->id}")
            ->assertRedirect('/admin/sites')
            ->assertSessionHas('status', '「平原遺跡」を削除しました。');

        $this->assertModelMissing($site);
    }

    public function test_non_admin_cannot_change_sites(): void
    {
        $site = Site::factory()->create();
        $user = User::factory()->create();

        $this->actingAs($user)->post('/admin/sites', $this->validInput())->assertForbidden();
        $this->actingAs($user)->put("/admin/sites/{$site->id}", $this->validInput())->assertForbidden();
        $this->actingAs($user)->delete("/admin/sites/{$site->id}")->assertForbidden();

        $this->assertSame(1, Site::count());
    }

    public function test_guest_cannot_change_sites(): void
    {
        $site = Site::factory()->create();

        $this->post('/admin/sites', $this->validInput())->assertRedirect('/admin/login');
        $this->delete("/admin/sites/{$site->id}")->assertRedirect('/admin/login');

        $this->assertSame(1, Site::count());
    }
}
