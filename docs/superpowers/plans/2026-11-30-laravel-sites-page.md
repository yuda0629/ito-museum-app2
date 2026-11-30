# Laravel 遺跡データ表示ページ Implementation Plan

> **For agentic workers:** REQUIRED SUB-SKILL: Use superpowers:subagent-driven-development (recommended) or superpowers:executing-plans to implement this plan task-by-task. Steps use checkbox (`- [ ]`) syntax for tracking.

**Goal:** `laravel/` に、伊都国遺跡 27 件を地図・一覧・詳細で表示し、検索と絞り込みができるページを作る。

**Architecture:** `sites` テーブル + `Site` Eloquent モデル（絞り込みスコープ・ピン色アクセサ）に CSV をシーダーで取り込む。`SiteController`（index/show）が Blade を返し、地図は Leaflet を Vite でバンドルして Blade に埋めた JSON から描画する。

**Tech Stack:** Laravel 13 / PHP 8.5（Sail）/ MySQL 8.4 / Blade / Tailwind 4 / Vite 8 / Leaflet 1.9 / PHPUnit

**Spec:** `docs/superpowers/specs/2026-11-30-laravel-sites-page-design.md`

## Global Constraints

- コマンドはすべて `laravel/` で `./vendor/bin/sail ...` 経由で実行する。
- テストは Sail の MySQL `testing` DB（`phpunit.xml` 既定）で動かす。設計書の「SQLite インメモリ」はこれに置き換え（`phpunit.xml` は SQLite に上書きしていないため）。
- データの正は `data/ito_sites_master.csv`。`laravel/database/data/ito_sites.csv` はそのコピー（UTF-8 BOM 付き、列: `name,lat,lng,type,period,desc,period_clean`）。
- 一覧は 10 件/ページ、ページ送りで検索条件を保持（`withQueryString()`）。
- ピン色は Python 版 `get_marker_color` と同じ判定順・同じ色名。
- 地図タイルは OpenStreetMap、帰属表示を出す。
- 画面の文言は日本語。

## Review Focus

1. **CSV 先頭の BOM** — 1 件目の遺跡名が `\u{FEFF}三雲南小路遺跡` にならないこと（Task 1 のテストで検証）。
2. **シーダーの再実行** — 2 回流しても 27 件のまま（Task 1）。
3. **絞り込み結果が 0 件** — 地図と表が空でも 500 にならず「該当する遺跡はありません」を出す（Task 2）。
4. **キーワードに `%` や `_`** — LIKE のワイルドカードとして全件一致しないようエスケープ（Task 1 のスコープテスト）。
5. **不正な `type` / `period_group`（一覧に無い値）** — エラーにせず 0 件として扱う（Task 2）。

---

### Task 1: データ層（マイグレーション・モデル・シーダー）

**Files:**
- Create: `laravel/database/data/ito_sites.csv`（`data/ito_sites_master.csv` をコピー）
- Create: `laravel/database/migrations/2026_11_30_000000_create_sites_table.php`
- Create: `laravel/app/Models/Site.php`
- Create: `laravel/database/factories/SiteFactory.php`
- Create: `laravel/database/seeders/SiteSeeder.php`
- Modify: `laravel/database/seeders/DatabaseSeeder.php`（`SiteSeeder` を呼ぶ）
- Test: `laravel/tests/Feature/SiteSeederTest.php`, `laravel/tests/Unit/SiteModelTest.php`（DB を使うため `RefreshDatabase` を付けた Feature 扱いでも可）

**Interfaces:**
- Produces:
  - テーブル `sites`: `id`, `name` string unique, `lat` decimal(9,6), `lng` decimal(9,6), `type` string, `period` string, `description` text, `period_group` string, timestamps
  - `Site::scopeKeyword(Builder $q, ?string $kw): Builder` — `name/type/period/description` の部分一致（空なら無条件、`%` `_` `\` をエスケープ）
  - `Site::scopeOfType(Builder $q, ?string $type): Builder` / `Site::scopeOfPeriodGroup(Builder $q, ?string $g): Builder` — 完全一致、空なら無条件
  - `Site::markerColor` アクセサ（`Attribute`）: string
  - `Site::typeOptions(): array<string>` / `Site::periodGroupOptions(): array<string>` — DB の distinct 値を昇順
  - `$casts`: `lat`, `lng` は `float`

- [ ] **Step 1: 失敗するテストを書く**

```php
// SiteSeederTest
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
    $s = Site::where('name', '三雲南小路遺跡')->first();
    $this->assertSame(['王墓', '弥生後期', '弥生時代'], [$s->type, $s->period, $s->period_group]);
    $this->assertEqualsWithDelta(33.5749, $s->lat, 1e-6);
    $this->assertSame('伊都国王墓クラスの中心的遺跡', $s->description);
}

// SiteModelTest（RefreshDatabase）
// marker_color: 王墓→red, 古墳→red（"墳"を含む）, 首長墓→orange, 集落→blue, 祭祀→purple,
//   工房→cadetblue, 港湾→lightblue, 行政拠点→darkgreen, 防衛施設→gray, 王権拠点→green（既定）
//   を dataProvider で検証
// keyword: name='平原遺跡' と '三雲南小路遺跡' を作り、keyword('平原') が 1 件、keyword(null) が 2 件
// keyword('%') が 0 件（ワイルドカードとして効かない）
// ofType('王墓') / ofPeriodGroup('古墳時代') が完全一致のみ返す
```

- [ ] **Step 2: 失敗を確認** — `./vendor/bin/sail artisan test --filter='SiteSeederTest|SiteModelTest'` → クラス未定義で FAIL
- [ ] **Step 3: マイグレーション・モデル・ファクトリー・シーダーを実装**
  - シーダー: `fopen` + `fgetcsv` で読み、1 行目ヘッダーの BOM（`"\u{FEFF}"`）を除去してから列名でマップ。`Site::upsert($rows, ['name'], [...更新列])`。
  - CSV パスは `database_path('data/ito_sites.csv')`。
- [ ] **Step 4: テストが通ることを確認** — 同コマンドで PASS
- [ ] **Step 5: 開発 DB に反映** — `./vendor/bin/sail artisan migrate && ./vendor/bin/sail artisan db:seed` → `Site::count()` が 27
- [ ] **Step 6: Commit** — `feat(laravel): 遺跡データのマイグレーション・モデル・シーダーを追加`

### Task 2: 一覧・詳細ページ（ルート・コントローラー・Blade）

**Files:**
- Modify: `laravel/routes/web.php`
- Create: `laravel/app/Http/Controllers/SiteController.php`
- Create: `laravel/resources/views/layouts/app.blade.php`, `laravel/resources/views/sites/index.blade.php`, `laravel/resources/views/sites/show.blade.php`
- Test: `laravel/tests/Feature/SitePageTest.php`（`RefreshDatabase`）
- Modify: `laravel/tests/Feature/ExampleTest.php`（`/` が `/sites` へ 302 になる前提に更新）

**Interfaces:**
- Consumes: Task 1 の `Site` スコープ・`markerColor`・`typeOptions()`・`periodGroupOptions()`
- Produces:
  - ルート: `GET /` → `redirect()->route('sites.index')`、`Route::resource('sites', SiteController::class)->only(['index','show'])`
  - `index(Request $r): View` — クエリ `q`, `type`, `period_group`。ビュー変数 `$sites`（10 件の Paginator, `withQueryString()`）, `$mapSites`（絞り込み全件の `[{id,name,type,period,lat,lng,color,url}]`）, `$types`, `$periodGroups`, `$filters`
  - `show(Site $site): View` — ビュー変数 `$site`, `$mapSites`（その 1 件）
  - 地図用 DOM: `<div id="site-map" data-sites='@json($mapSites)'>`（Task 3 がこれを読む）

- [ ] **Step 1: 失敗するテストを書く**（`setUp()` で `$this->withoutVite()` を呼び、ビルド前でも通るようにする）

```php
test_root_redirects_to_sites_index(): get('/') → assertRedirect(route('sites.index'))
test_index_lists_sites(): 2 件作成 → get('/sites') OK, 両方の name が見える
test_index_filters_by_keyword(): get('/sites?q=平原') → '平原遺跡' 見える, '三雲南小路遺跡' 見えない
test_index_filters_by_type_and_period_group(): type=王墓 / period_group=古墳時代 で該当のみ
test_index_paginates_10_and_keeps_query(): 12 件作成 → 1 ページ目 10 件, 次ページリンクに 'q=' と 'page=2' を含む（q を付けて検証）
test_index_shows_empty_message(): get('/sites?q=存在しない') → OK, '該当する遺跡はありません'
test_index_unknown_type_returns_empty_not_error(): get('/sites?type=不明') → OK, '該当する遺跡はありません'
test_show_displays_site(): get(route('sites.show', $s)) → name, type, period, description, 緯度経度が見える
test_show_returns_404_for_missing(): get('/sites/999999') → assertNotFound()
```

- [ ] **Step 2: 失敗を確認** — `./vendor/bin/sail artisan test --filter=SitePageTest` → FAIL
- [ ] **Step 3: ルート・コントローラー・Blade を実装**
  - `layouts/app.blade.php`: `@vite(['resources/css/app.css','resources/js/app.js'])`、ヘッダーに「伊都国遺跡デジタルアーカイブ」とトップへのリンク。
  - `index`: GET フォーム（キーワード入力・種類 select・時代 select・「検索」「クリア」）、`#site-map`、表（遺跡名は詳細リンク・種類・時代）、`$sites->links()`、件数表示「N 件」。
  - `show`: 戻るリンク、定義リスト（種類・時代・時代区分・説明・緯度・経度）、小さめの `#site-map`。
- [ ] **Step 4: テスト（全体）が通ることを確認** — `./vendor/bin/sail artisan test` → 全 PASS
- [ ] **Step 5: Commit** — `feat(laravel): 遺跡の一覧・詳細ページを追加`

### Task 3: 地図（Leaflet）とビルド・README

**Files:**
- Modify: `laravel/package.json`（`leaflet` を dependencies に追加）
- Create: `laravel/resources/js/site-map.js`
- Modify: `laravel/resources/js/app.js`（`site-map.js` を import）
- Modify: `laravel/resources/css/app.css`（`@import 'leaflet/dist/leaflet.css';`、`#site-map` の高さ）
- Modify: `README.md`（Laravel 版の初回手順に `sail artisan db:seed` と `sail npm install && sail npm run build`、URL を `/sites` に）

**Interfaces:**
- Consumes: Task 2 の `#site-map[data-sites]`（要素が無ければ何もしない）
- Produces: `initSiteMap(el: HTMLElement): void`

- [ ] **Step 1: Leaflet を追加** — `./vendor/bin/sail npm install leaflet@^1.9`
- [ ] **Step 2: `initSiteMap` を実装**
  - `L.map` + OSM タイル（attribution `&copy; OpenStreetMap contributors`）。
  - 各遺跡を `L.circleMarker`（`color`/`fillColor` = `site.color`, radius 8）で置き、popup に遺跡名（詳細リンク）・種類・時代。
  - 1 件なら `setView([lat,lng], 15)`、複数なら `fitBounds`（padding 付き）、0 件なら伊都国周辺 `[33.57, 130.2]` zoom 12。
  - CircleMarker を使うので Leaflet 既定アイコン画像の Vite パス問題は発生しない。
- [ ] **Step 3: ビルド確認** — `./vendor/bin/sail npm run build` → エラーなく `public/build/manifest.json` 生成
- [ ] **Step 4: テスト全体が通ることを確認** — `./vendor/bin/sail artisan test` → 全 PASS（Vite manifest があってもなくても通ること）
- [ ] **Step 5: ブラウザ確認** — http://localhost/sites で 27 ピン表示・絞り込みでピンと表が連動・詳細ページの地図、コンソールエラーなし
- [ ] **Step 6: README 更新**
- [ ] **Step 7: Commit** — `feat(laravel): Leaflet で遺跡地図を表示、README を更新`
