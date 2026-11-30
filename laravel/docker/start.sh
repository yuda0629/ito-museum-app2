#!/bin/sh
# 本番コンテナの起動スクリプト（Dockerfile の CMD から呼ばれる）。
set -e

# APP_KEY は Spaces の「Secrets」で設定する。未設定でも動くように一時的な鍵を作るが、
# その場合は再起動のたびに鍵が変わる（閲覧専用で Cookie しか使わないので実害は小さい）。
if [ -z "${APP_KEY:-}" ]; then
    APP_KEY="base64:$(php -r 'echo base64_encode(random_bytes(32));')"
    export APP_KEY
    echo "APP_KEY が未設定のため一時的な鍵を生成しました。Secrets に APP_KEY を設定してください。" >&2
fi

# 環境変数が確定してから設定・ルート・ビューをキャッシュする。
php artisan optimize --no-interaction

exec php artisan serve --host=0.0.0.0 --port="${PORT:-7860}" --no-reload
