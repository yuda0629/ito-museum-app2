# 本番（公開）用のイメージ。Hugging Face Spaces（Docker SDK）での公開を想定している。
# 開発には使わない（開発は compose.yaml の Laravel Sail を使う）。
#
# - データは閲覧専用の 27 件なので、DB はイメージ内の SQLite に焼き込む（外部 DB 不要）。
# - ポートは Spaces の既定 7860。README.md の app_port と合わせる。

# --- 1. PHP の依存パッケージ ---------------------------------------------------------
FROM composer:2 AS vendor
WORKDIR /app
COPY composer.json composer.lock ./
RUN composer install --no-dev --no-interaction --no-progress --prefer-dist \
        --no-scripts --no-autoloader --ignore-platform-reqs
COPY . .
RUN composer dump-autoload --no-dev --optimize --no-scripts

# --- 2. フロントエンド（Tailwind・Leaflet）のビルド -----------------------------------
# Tailwind がページ送りのビューを vendor/ から読むので、vendor を先に用意しておく。
FROM node:22-bookworm-slim AS assets
WORKDIR /app
COPY package.json package-lock.json ./
RUN npm ci --no-audit --no-fund
COPY . .
COPY --from=vendor /app/vendor ./vendor
RUN npm run build

# --- 3. 実行用イメージ -----------------------------------------------------------------
FROM php:8.5-cli-bookworm

# AWS Lambda で動かすときに、Lambda のリクエストを HTTP（ポート $PORT）に変換する拡張。
# Lambda 以外（Docker・Hugging Face・Render など）では何もしない。
COPY --from=public.ecr.aws/awsguru/aws-lambda-adapter:0.9.1 /lambda-adapter /opt/extensions/lambda-adapter

# Spaces はコンテナを UID 1000 で動かすので、そのユーザーにファイルを持たせる。
RUN useradd --create-home --uid 1000 user
WORKDIR /app

COPY --chown=user . .
COPY --chown=user --from=vendor /app/vendor ./vendor
COPY --chown=user --from=assets /app/public/build ./public/build

ENV APP_NAME="伊都国遺跡デジタルアーカイブ" \
    APP_ENV=production \
    APP_DEBUG=false \
    LOG_CHANNEL=stderr \
    LOG_LEVEL=warning \
    DB_CONNECTION=sqlite \
    DB_DATABASE=/app/database/database.sqlite \
    SESSION_DRIVER=cookie \
    CACHE_STORE=file \
    CACHE_FILE_PATH=/tmp/laravel-cache \
    QUEUE_CONNECTION=sync \
    TRUSTED_PROXIES=* \
    ADMIN_ENABLED=false \
    PHP_CLI_SERVER_WORKERS=4 \
    PORT=7860 \
    APP_CONFIG_CACHE=/tmp/laravel-config.php \
    APP_ROUTES_CACHE=/tmp/laravel-routes.php \
    APP_EVENTS_CACHE=/tmp/laravel-events.php \
    APP_SERVICES_CACHE=/tmp/laravel-services.php \
    APP_PACKAGES_CACHE=/tmp/laravel-packages.php \
    VIEW_COMPILED_PATH=/tmp/laravel-views
# ↑ 実行時に書き込むキャッシュはすべて /tmp に置く（Lambda は /tmp 以外が読み取り専用のため）。

USER user

# 遺跡データ（database/data/ito_sites.csv）を SQLite に取り込む。
RUN touch database/database.sqlite \
    && php artisan migrate --force --seed --no-interaction

EXPOSE 7860

CMD ["sh", "docker/start.sh"]
