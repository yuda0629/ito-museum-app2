<?php

namespace App\Console\Commands;

use App\Models\User;
use Illuminate\Console\Command;
use Illuminate\Support\Facades\Validator;
use Illuminate\Support\Str;

/**
 * 管理者を作る（既にいるメールアドレスなら管理者にしてパスワードを設定し直す）。
 * 一般の新規登録画面は作らないので、管理者はこのコマンドでだけ作れる。
 */
class CreateAdmin extends Command
{
    protected $signature = 'admin:create {email : 管理者のメールアドレス} {--name=管理者 : 表示名}';

    protected $description = '管理画面にログインできる管理者ユーザーを作成する';

    public function handle(): int
    {
        $email = (string) $this->argument('email');

        if (Validator::make(['email' => $email], ['email' => 'required|email|max:255'])->fails()) {
            $this->error('メールアドレスの形式が正しくありません。');

            return self::FAILURE;
        }

        $password = (string) $this->secret('パスワード（8 文字以上）');
        $confirmation = (string) $this->secret('確認のため、もう一度入力してください');

        if (mb_strlen($password) < 8) {
            $this->error('パスワードは 8 文字以上にしてください。');

            return self::FAILURE;
        }

        if (! hash_equals($password, $confirmation)) {
            $this->error('パスワードが一致しません。');

            return self::FAILURE;
        }

        $user = User::firstOrNew(['email' => $email]);
        $user->name = (string) $this->option('name');
        $user->password = $password;
        $user->is_admin = true;
        // パスワードを設定し直したら「ログイン状態を保持する」も無効にする（盗まれたクッキー対策）。
        // ほかの端末のセッションは、管理画面の auth.session ミドルウェアがパスワード変更を検知して切る。
        $user->setRememberToken(Str::random(60));
        $user->save();

        $this->info("管理者 {$email} を".($user->wasRecentlyCreated ? '作成' : '更新').'しました。');

        return self::SUCCESS;
    }
}
