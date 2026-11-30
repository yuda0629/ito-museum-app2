<?php

namespace Tests\Feature\Admin;

use App\Models\User;
use Illuminate\Foundation\Testing\RefreshDatabase;
use Tests\TestCase;

class AdminAuthTest extends TestCase
{
    use RefreshDatabase;

    protected function setUp(): void
    {
        parent::setUp();

        $this->withoutVite();
    }

    public function test_guest_is_redirected_to_admin_login(): void
    {
        $this->get('/admin/sites')->assertRedirect('/admin/login');
    }

    public function test_login_page_is_shown(): void
    {
        $this->get('/admin/login')
            ->assertOk()
            ->assertSee('管理者ログイン')
            ->assertSee('name="email"', false)
            ->assertSee('name="password"', false);
    }

    public function test_admin_can_log_in_and_is_sent_to_site_list(): void
    {
        $admin = User::factory()->admin()->create(['email' => 'admin@example.com']);

        $this->post('/admin/login', ['email' => 'admin@example.com', 'password' => 'password'])
            ->assertRedirect('/admin/sites');

        $this->assertAuthenticatedAs($admin);
    }

    public function test_wrong_password_is_rejected(): void
    {
        User::factory()->admin()->create(['email' => 'admin@example.com']);

        $this->from('/admin/login')
            ->post('/admin/login', ['email' => 'admin@example.com', 'password' => 'wrong'])
            ->assertRedirect('/admin/login')
            ->assertSessionHasErrors('email');

        $this->assertGuest();
    }

    public function test_login_validation_messages_are_in_japanese(): void
    {
        $this->post('/admin/login', ['email' => 'not-an-email', 'password' => ''])
            ->assertSessionHasErrors([
                'email' => 'メールアドレスの形式で入力してください。',
                'password' => 'パスワードを入力してください。',
            ]);
    }

    public function test_non_admin_user_cannot_log_in_to_admin(): void
    {
        User::factory()->create(['email' => 'user@example.com']);

        $this->from('/admin/login')
            ->post('/admin/login', ['email' => 'user@example.com', 'password' => 'password'])
            ->assertRedirect('/admin/login')
            ->assertSessionHasErrors('email');

        $this->assertGuest();
    }

    public function test_logged_in_non_admin_gets_403(): void
    {
        $this->actingAs(User::factory()->create())
            ->get('/admin/sites')
            ->assertForbidden();
    }

    public function test_login_is_throttled_after_five_attempts(): void
    {
        for ($i = 0; $i < 5; $i++) {
            $this->post('/admin/login', ['email' => 'x@example.com', 'password' => 'wrong']);
        }

        $this->post('/admin/login', ['email' => 'x@example.com', 'password' => 'wrong'])
            ->assertStatus(429);
    }

    public function test_admin_can_log_out(): void
    {
        $this->actingAs(User::factory()->admin()->create())
            ->post('/admin/logout')
            ->assertRedirect('/admin/login');

        $this->assertGuest();
    }

    public function test_admin_screens_are_404_when_admin_is_disabled(): void
    {
        config(['admin.enabled' => false]);

        $this->get('/admin/login')->assertNotFound();
        $this->post('/admin/login', ['email' => 'a@example.com', 'password' => 'x'])->assertNotFound();
        $this->actingAs(User::factory()->admin()->create())->get('/admin/sites')->assertNotFound();
    }
}
