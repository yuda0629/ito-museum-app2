# Laravel 版 遺跡データ表示ページ 設計

日付: 2026-11-30

## 目的
ポートフォリオとして、伊都国遺跡データを Laravel で表示するページを作る。
見た人が「マイグレーション / シーダー / Eloquent / コントローラー / Blade / テスト」を
一通り書けると分かることが目的。

- **ゴール**: 遺跡を地図と一覧で見られ、検索・絞り込み・詳細表示ができる。
- **やらないこと**: 管理画面・ログイン・データ編集・API 化・SPA 化。
- **失敗とみなすもの**: Laravel の要素が薄い（CSV を直読みするだけ等）／テストがない。

## アプローチ
| 案 | 内容 | 判断 |
|----|------|------|
| A | MySQL + Eloquent + Blade（一覧・詳細・地図） | **採用**（Laravel の基本要素を最も素直に見せられる） |
| B | CSV をサービスクラスで直読み | 不採用（Eloquent・マイグレーションが出てこない） |
| C | JSON API + Inertia/Vue SPA | 不採用（フロント比重が大きく Laravel 部分が薄く見える） |

## 設計
**データ**
- `sites` テーブル: `id, name, lat (decimal 9,6), lng (decimal 9,6), type, period, description, period_group, timestamps`
- `Site` モデル: 絞り込み用スコープ `keyword()`（名前・種類・時代・説明の部分一致）、`ofType()`、`ofPeriodGroup()`。
  種類→ピン色は Python 版 `TYPE_COLORS` と同じ対応をモデルのアクセサで返す。
- `SiteSeeder`: CSV（27 件）を読み込み、`name` をキーに upsert（何度流しても重複しない）。

**画面・ルート**
- `GET /sites`（`sites.index`）: 上に検索フォーム（キーワード・種類・時代）、地図（絞り込み結果を全件ピン表示）、
  下に表（遺跡名・種類・時代、10 件ずつページ送り。条件はページ送りでも保持）。
- `GET /sites/{site}`（`sites.show`）: 種類・時代・説明・座標と、その遺跡だけの小さな地図。存在しない ID は 404。
- `GET /` は `/sites` へリダイレクト。

**テスト（Feature）**
- 一覧が表示される／キーワード・種類・時代で絞り込める／詳細が表示される／存在しない ID は 404／シーダーで 27 件入る。

## 私（Claude）の判断で決めた点
- **CSV の置き場所**: Sail のコンテナからは `laravel/` しか見えないため、`data/ito_sites_master.csv` を
  `laravel/database/data/ito_sites.csv` にコピーする（Python 版と同じく「マスターを正としてコピー」の運用）。
- **フロント**: Laravel 13 標準の Vite + Tailwind を使い、Leaflet は npm で入れる（CDN ではなくビルドに含める）。
  そのため初回は `sail npm install && sail npm run build` が必要になり、README に追記する。
- **地図タイル**: OpenStreetMap（Python 版と同じ）。
- **テスト DB**: `phpunit.xml` 既定の SQLite インメモリ。

## 実装側に任せる点
- 画面の細かな見た目（配色・余白）。ピン色の凡例の有無。
