<?php

namespace Tests\Feature\Admin;

use App\Models\User;
use Illuminate\Foundation\Testing\RefreshDatabase;
use Illuminate\Support\Facades\Hash;
use Tests\TestCase;

class CreateAdminCommandTest extends TestCase
{
    use RefreshDatabase;

    public function test_it_creates_an_admin_with_a_hashed_password(): void
    {
        $this->artisan('admin:create', ['email' => 'admin@example.com', '--name' => '管理者'])
            ->expectsQuestion('パスワード（8 文字以上）', 'secret-pass-1')
            ->expectsQuestion('確認のため、もう一度入力してください', 'secret-pass-1')
            ->assertSuccessful();

        $user = User::where('email', 'admin@example.com')->firstOrFail();
        $this->assertTrue($user->is_admin);
        $this->assertSame('管理者', $user->name);
        $this->assertTrue(Hash::check('secret-pass-1', $user->password));
    }

    public function test_it_promotes_an_existing_user_and_resets_the_password(): void
    {
        User::factory()->create(['email' => 'user@example.com']);

        $this->artisan('admin:create', ['email' => 'user@example.com'])
            ->expectsQuestion('パスワード（8 文字以上）', 'another-pass-2')
            ->expectsQuestion('確認のため、もう一度入力してください', 'another-pass-2')
            ->assertSuccessful();

        $user = User::where('email', 'user@example.com')->firstOrFail();
        $this->assertTrue($user->is_admin);
        $this->assertTrue(Hash::check('another-pass-2', $user->password));
        $this->assertSame(1, User::count());
    }

    public function test_resetting_the_password_invalidates_remember_me_logins(): void
    {
        $user = User::factory()->admin()->create(['email' => 'admin@example.com', 'remember_token' => 'old-remember-token']);

        $this->artisan('admin:create', ['email' => 'admin@example.com'])
            ->expectsQuestion('パスワード（8 文字以上）', 'brand-new-pass')
            ->expectsQuestion('確認のため、もう一度入力してください', 'brand-new-pass')
            ->assertSuccessful();

        $this->assertNotSame('old-remember-token', $user->fresh()->remember_token);
    }

    public function test_it_fails_when_passwords_do_not_match(): void
    {
        $this->artisan('admin:create', ['email' => 'admin@example.com'])
            ->expectsQuestion('パスワード（8 文字以上）', 'secret-pass-1')
            ->expectsQuestion('確認のため、もう一度入力してください', 'different-pass')
            ->assertFailed();

        $this->assertSame(0, User::count());
    }

    public function test_it_rejects_short_password_and_invalid_email(): void
    {
        $this->artisan('admin:create', ['email' => 'admin@example.com'])
            ->expectsQuestion('パスワード（8 文字以上）', 'short')
            ->expectsQuestion('確認のため、もう一度入力してください', 'short')
            ->assertFailed();

        $this->artisan('admin:create', ['email' => 'not-an-email'])
            ->assertFailed();

        $this->assertSame(0, User::count());
    }
}
