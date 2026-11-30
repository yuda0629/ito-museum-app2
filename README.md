---
title: 伊都国遺跡デジタルアーカイブ
emoji: 🗺️
colorFrom: blue
colorTo: green
sdk: streamlit
sdk_version: "1.57.0"
app_file: python/app_streamlit.py
pinned: false
---

# 伊都国遺跡デジタルアーカイブ

[![Laravel tests](https://github.com/yuda0629/ito-museum-app2/actions/workflows/laravel-tests.yml/badge.svg)](https://github.com/yuda0629/ito-museum-app2/actions/workflows/laravel-tests.yml)

福岡県糸島市に広がる伊都国の遺跡を地図上に可視化するプロジェクトです。  
Python（Streamlit）・R（Shiny）・PHP（Laravel 13）の 3 実装を収録しています。

## サンプル画像
<img width="1294" height="480" alt="b" src="https://github.com/user-attachments/assets/2f2218c9-891c-42b5-bd4f-4d77985827a2" />

🗺️ [Python 版を試す（Hugging Face Spaces）](https://huggingface.co/spaces/yuda0629/ito-museum-app2)  
🏺 [Laravel 版を試す（AWS Lambda）](https://xg3da4e3kfsxpxvvg7tdaxyshi0turhl.lambda-url.ap-southeast-2.on.aws/sites)


## 機能

- 遺跡の種類（王墓・首長墓・集落など）ごとにカラーピンで地図表示
- キーワード検索（遺跡名・種類・時代・説明）
- 時代フィルター（弥生・古墳・奈良など）
- 遺跡詳細パネル（種類・時代・説明・座標）

**Laravel 版で追加した機能**

- 種類での絞り込み（キーワード・時代と組み合わせ可能）
- 一覧表のページ送り（10 件ずつ、検索条件を保持）
- 遺跡ごとの詳細ページ（`/sites/{id}` で直接開ける、地図つき）
- 遺跡データを MySQL に取り込み（マイグレーション・シーダー、再実行しても重複なし）
- REST API（`/api/v1/sites`：一覧・詳細、絞り込み・ページ送り、不正な値は 422）
- 管理画面（`/admin`：管理者ログイン、遺跡の登録・編集・削除、入力チェック）
- PHPUnit による Feature テスト（GitHub Actions で push のたびに MySQL・SQLite の両方で自動実行、Pint でコード規約もチェック）

## 動作要件

| ツール | バージョン |
|--------|-----------|
| Python | 3.9 以上 |
| R | 4.0 以上 |
| pip / CRAN パッケージ | requirements.txt / install.packages() 参照 |
| Docker（Laravel 版） | Docker Desktop または Colima（Docker Compose v2 対応） |

## 構成図

Laravel 版は、開発を Docker（Laravel Sail）、テストを GitHub Actions、公開を AWS Lambda で行っています。
AWS のリソースは Terraform で管理しています。

```mermaid
flowchart LR
    subgraph dev["開発（Mac）"]
        direction TB
        csv[/"遺跡データ CSV（27 件）"/]
        sail["Laravel 13（Laravel Sail）<br/>画面・REST API・管理画面"]
        mysql[("MySQL 8.4")]
        tf["Terraform"]
        csv -- "シーダー" --> mysql
        sail --- mysql
    end

    subgraph gh["GitHub"]
        direction TB
        repo["リポジトリ"]
        actions["GitHub Actions<br/>PHPUnit（MySQL・SQLite）・Pint"]
        repo -- "push・PR ごと" --> actions
    end

    subgraph aws["AWS（ap-southeast-2）"]
        direction TB
        ecr["ECR<br/>コンテナイメージ"]
        url["Lambda 関数 URL（HTTPS）"]
        lambda["Lambda（arm64）<br/>Lambda Web Adapter<br/>Laravel 13＋SQLite（読み取り専用）"]
        logs["CloudWatch Logs（14 日）"]
        budget["Budgets（月 1 ドルで通知）"]
        url --> lambda
        ecr -- "イメージ" --> lambda
        lambda --> logs
    end

    user(["閲覧者・API 利用者"])

    sail -- "git push" --> repo
    sail -- "docker build・push<br/>（CSV を SQLite に焼き込み）" --> ecr
    tf -. "構成を管理" .-> aws
    user -- "/sites・/api/v1/sites" --> url
```

- **公開環境は閲覧専用です。** 遺跡データはビルド時に CSV から SQLite に焼き込み、Lambda では読み取りだけを行います。
  そのため管理画面（`/admin`）は開発環境だけで使い、公開環境では無効（404）にしています。
- **Python（Streamlit）版**は Hugging Face Spaces、R（Shiny）版は手元で動かします（図は Laravel 版のみ）。
- **費用は 0 円を目標にしています。** 常時起動のサーバーやロードバランサーを使わず、Lambda の無料枠の範囲で動かしています。

## 構成

```
.
├── python/                  # Python / Streamlit アプリ（HuggingFace Spaces 用）
│   ├── app_streamlit.py     # Streamlit エントリポイント
│   ├── app.py               # コアロジック（CSV 読み込み・データ加工）
│   ├── ito_sites_clean.csv  # 遺跡データ
│   ├── requirements.txt
│   └── tests/               # pytest テスト
├── data/
│   └── ito_sites_master.csv # 遺跡データ（マスター）
├── r/                       # R / Shiny アプリ
│   ├── app.R
│   ├── app_advanced.R
│   └── Dockerfile
├── laravel/                 # Laravel 13 / Sail 開発環境
│   ├── compose.yaml         # Sail（app / MySQL / Redis / Mailpit）
│   └── .env.example
├── requirements.txt         # Spaces 用（python/ と同内容）
├── CONTRIBUTING.md
└── README.md
```

> `python/app.py` はデータ処理のコアロジックを担い、`app_streamlit.py` から
> インポートされます。`ito_sites_clean.csv` は `data/ito_sites_master.csv` と
> 同一内容です（マスターを正としてアプリ用にコピーしています）。

## ローカル起動

### Python 版

```bash
cd python
python3 -m venv .venv
source .venv/bin/activate        # Windows: .venv\Scripts\activate
pip install -r requirements.txt
streamlit run app_streamlit.py
```

ブラウザで http://localhost:8501 が自動的に開きます。

#### テスト

```bash
cd python
pip install pytest
python -m pytest tests/ -v
```

### R 版

```r
install.packages(c("shiny", "leaflet", "dplyr", "readr"))
shiny::runApp("r/app.R")
```

起動後、コンソールに表示される `http://127.0.0.1:<ポート>` をブラウザで開いてください。

### Laravel 版（Laravel Sail）

Docker 上で PHP 8.5 / MySQL 8.4 / Redis / Mailpit が動きます。ローカルに PHP や Composer は不要です。

**遺跡一覧（地図・検索・絞り込み）**

![Laravel 版の遺跡一覧ページ](docs/images/laravel-sites-index.png)

**遺跡の詳細**

![Laravel 版の遺跡詳細ページ](docs/images/laravel-sites-show.png)

| URL | 内容 |
|-----|------|
| http://localhost/sites | 遺跡一覧（地図・検索・時代/種類の絞り込み） |
| http://localhost/sites/{id} | 遺跡の詳細 |
| http://localhost:8025 | Mailpit（送信メールの確認） |
| http://localhost/api/v1/sites | REST API（下記） |
| http://localhost/admin/login | 管理画面（下記） |

#### 管理画面

管理者がログインして、遺跡の登録・編集・削除を行う画面です。一般の新規登録はなく、管理者は次のコマンドで作ります
（パスワードはその場で 2 回入力します。既存のメールアドレスなら管理者にしてパスワードを設定し直します）。

```bash
./vendor/bin/sail artisan admin:create you@example.com --name=管理者
```

- ログインの試行は、同じメールアドレスと IP の組み合わせで 1 分 5 回、同じメールアドレスへは IP を問わず 1 分 20 回まで。
  管理者以外のユーザーは管理画面に入れません（403）。`admin:create` でパスワードを設定し直すと、ほかの端末のログインも切れます。
- 公開環境（AWS Lambda）はデータを書き込めないため、管理画面は無効（`ADMIN_ENABLED=false` で 404）です。

#### REST API

遺跡データを JSON で返す読み取り専用の API です。アクセスは同じ IP アドレスから 1 分あたり 60 回までです
（公開環境の AWS Lambda では、サーバーのインスタンスごとに数えます）。

| メソッド | パス | 内容 |
|---|---|---|
| GET | `/api/v1/sites` | 遺跡の一覧（ページ送りつき） |
| GET | `/api/v1/sites/{id}` | 遺跡の詳細。存在しない ID は 404 |

一覧のクエリパラメーター（すべて省略可）:

| パラメーター | 内容 | 例 |
|---|---|---|
| `q` | 遺跡名・種類・時代・説明の部分一致（100 文字まで） | `q=平原` |
| `type` | 種類の完全一致 | `type=王墓` |
| `period_group` | 時代区分の完全一致 | `period_group=古墳時代` |
| `page` | ページ番号（1〜1,000,000） | `page=2` |
| `per_page` | 1 ページの件数（1〜50、既定 10） | `per_page=20` |

不正な値（`per_page=abc` など）は 422 と、どの項目が誤りかを `errors` で返します。

```bash
curl 'http://localhost/api/v1/sites?type=王墓&per_page=1'
```

```json
{
  "data": [
    {
      "id": 1,
      "name": "三雲南小路遺跡",
      "type": "王墓",
      "period": "弥生後期",
      "period_group": "弥生時代",
      "description": "伊都国王墓クラスの中心的遺跡",
      "location": { "lat": 33.5749, "lng": 130.1998 },
      "marker_color": "red",
      "links": {
        "self": "http://localhost/api/v1/sites/1",
        "web": "http://localhost/sites/1"
      }
    }
  ],
  "links": {
    "first": "http://localhost/api/v1/sites?type=%E7%8E%8B%E5%A2%93&per_page=1&page=1",
    "last": "http://localhost/api/v1/sites?type=%E7%8E%8B%E5%A2%93&per_page=1&page=2",
    "prev": null,
    "next": "http://localhost/api/v1/sites?type=%E7%8E%8B%E5%A2%93&per_page=1&page=2"
  },
  "meta": { "current_page": 1, "from": 1, "last_page": 2, "per_page": 1, "to": 1, "total": 2, "path": "http://localhost/api/v1/sites", "links": ["…"] }
}
```

<details>
<summary><strong>初回セットアップ</strong></summary>

```bash
cd laravel
cp .env.example .env
```

`.env` のデータベース設定を Sail 用に書き換えます。

```dotenv
APP_URL=http://localhost

DB_CONNECTION=mysql
DB_HOST=mysql
DB_PORT=3306
DB_DATABASE=laravel
DB_USERNAME=sail
DB_PASSWORD=password

REDIS_HOST=redis
MAIL_MAILER=smtp
MAIL_HOST=mailpit
MAIL_PORT=1025
```

Composer の依存パッケージを Docker 経由でインストールします（`vendor/` は Git 管理外のため）。
ローカルに PHP / Composer がある場合は `composer install` だけでも構いません。

```bash
docker run --rm -u "$(id -u):$(id -g)" -v "$(pwd):/app" -w /app \
  composer:2 composer install --ignore-platform-reqs
```

> Colima は既定でホームディレクトリ配下しか Docker に共有しません。リポジトリは
> ホームディレクトリ配下に clone してください。

コンテナを起動し、アプリケーションキーの生成、マイグレーション、遺跡データ（27 件）の取り込み、
フロントエンド（Tailwind・Leaflet）のビルドを行います。初回はアプリイメージのビルドに数十分かかることがあります。

```bash
./vendor/bin/sail up -d
./vendor/bin/sail artisan key:generate
./vendor/bin/sail artisan migrate --seed
./vendor/bin/sail npm install
./vendor/bin/sail npm run build
```

> 遺跡データは `laravel/database/data/ito_sites.csv`（`data/ito_sites_master.csv` のコピー）から
> 取り込みます。マスターを更新したらコピーし直して `./vendor/bin/sail artisan db:seed` を
> 実行してください（何度実行しても重複しません）。

> ポート 80 / 3306 / 6379 / 8025 が他のアプリと重なる場合は、`.env` に
> `APP_PORT=8080` や `FORWARD_DB_PORT=33060` などを追加して変更できます。

</details>

<details>
<summary><strong>よく使うコマンド</strong></summary>

```bash
./vendor/bin/sail up -d          # 起動
./vendor/bin/sail down           # 停止
./vendor/bin/sail artisan test   # テスト
./vendor/bin/sail composer require <パッケージ>
./vendor/bin/sail npm run dev    # フロントエンドを変更しながら確認
```

> `sail up` したまま長時間経つと、まれにページが 500（`Failed opening required '/index.php'`）に
> なることがあります。その場合は `./vendor/bin/sail restart laravel.test` で復旧します。

> **Colima を使う場合**: Mac の再起動後は `colima start` で Docker を起動してから
> `sail up` してください。

</details>

<details>
<summary><strong>AWS Lambda で公開する</strong></summary>

`laravel/Dockerfile` のイメージを、[Lambda Web Adapter](https://github.com/awslabs/aws-lambda-web-adapter) で
そのまま Lambda（arm64）上で動かし、関数 URL で HTTPS 公開しています。遺跡データはイメージ内の SQLite に
焼き込み済みで、実行時に書き込むキャッシュはすべて `/tmp` に置くため、読み取り専用の Lambda でも動きます。

| リソース | 名前 |
|---|---|
| ECR リポジトリ | `ito-museum-laravel` |
| Lambda 関数（arm64・512MB） | `ito-museum-laravel`（関数 URL・認証なし） |
| IAM ロール | `ito-museum-laravel-lambda`（CloudWatch Logs への書き込みのみ） |
| 予算アラート | `ito-museum-monthly-1usd`（月 1 ドル） |

AWS のリソースは `infra/terraform/` の Terraform で管理しています（手作業で作ったものを import で取り込み済み）。
state はローカル（`infra/terraform/terraform.tfstate`、Git 対象外）に置き、`APP_KEY` を含むので共有しません。

```bash
cd infra/terraform
cp terraform.tfvars.example terraform.tfvars   # 予算アラートの送り先を入れる
aws login --region ap-southeast-2
terraform init
terraform plan    # 差分の確認
terraform apply
```

- 予算アラートは、クレジットを差し引く**前**の利用額で判定します（無料プランではクレジットで実費が 0 になり、通知が来ないため）。
- Lambda のログは 14 日で消えます。
- 常時起動の **ECS（Fargate）版**の Terraform も [`infra/terraform-ecs/`](infra/terraform-ecs/README.md) に用意しています（費用がかかるため未適用）。

更新するときは、Apple Silicon の Mac でイメージをビルドして ECR に push し、Lambda のイメージを差し替えます。
Lambda は複数の manifest をまとめた「イメージインデックス」を受け付けないため、arm64 本体のダイジェストを指定します。

```bash
cd laravel
ACC=$(aws sts get-caller-identity --query Account --output text)
REPO=${ACC}.dkr.ecr.ap-southeast-2.amazonaws.com/ito-museum-laravel
aws ecr get-login-password | docker login --username AWS --password-stdin ${ACC}.dkr.ecr.ap-southeast-2.amazonaws.com
docker build -t ${REPO}:latest . && docker push ${REPO}:latest
DIGEST=$(aws ecr batch-get-image --repository-name ito-museum-laravel --image-ids imageTag=latest \
  --query 'images[0].imageManifest' --output text \
  | python3 -c 'import sys,json; print(next(m["digest"] for m in json.load(sys.stdin)["manifests"] if m.get("platform",{}).get("architecture")=="arm64"))')
aws lambda update-function-code --function-name ito-museum-laravel --image-uri ${REPO}@${DIGEST}
```

公開用イメージを手元で確認する場合（Lambda と同じく `/tmp` 以外を読み取り専用にして起動）:

```bash
cd laravel
docker build -t ito-museum-laravel .
docker run --rm --read-only --tmpfs /tmp -p 7860:7860 ito-museum-laravel   # http://localhost:7860/sites
```

</details>

## 技術スタック

| レイヤー | 技術 |
|----------|------|
| Python | Streamlit / Folium / pandas |
| R | Shiny / leaflet |
| PHP | Laravel 13 / Laravel Sail（MySQL 8.4・Redis・Mailpit） |
| インフラ（Laravel 版） | AWS Lambda（arm64・Lambda Web Adapter・関数 URL）/ ECR / IAM / Budgets / CloudWatch Logs、Terraform で管理（ECS on Fargate＋ALB 版のコードも用意） |
| 地図タイル | OpenStreetMap |

## 🛠️ 技術的な詳細と工夫

- **Data Pipeline**: 行政のオープンデータ（CSV/JSON）を R の tidyverse パッケージでクレンジングし、空間情報（緯度経度）を Leaflet で扱える形式に最適化しています。
- **UI/UX**: 考古学に馴染みがない層でも直感的に操作できるよう、サイドバーによる時代別（縄文・弥生・古墳など）の動的フィルタリングを実装しました。
- **Performance**: 多数のプロットによる描画負荷を軽減するため、Marker Cluster の採用を検討するなど、実務レベルのパフォーマンス最適化を意識しています。

## 開発参加

変更は Pull Request とレビューを前提にしています。詳細は [CONTRIBUTING.md](CONTRIBUTING.md) を参照してください。  
バグ報告・機能提案は Issues からお気軽にどうぞ。

## ⚖️ ライセンス & オープンデータ

- **License**: MIT License
- **Data Source**: 本アプリは福岡県オープンデータサイトおよび糸島市オープンデータの情報を元に作成されています。データの一次情報については各オープンデータサイトをご確認ください。
