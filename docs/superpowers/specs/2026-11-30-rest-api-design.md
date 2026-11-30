# 遺跡 REST API 設計

日付: 2026-11-30 / ロードマップ 1 番（2 番の管理者ログイン・CRUD の土台）

## 目的
ポートフォリオとして、画面版と同じ遺跡データを JSON で返す読み取り専用 API を作る。
2 番で Sanctum の管理者ログインと登録・編集・削除を足すため、Sanctum もここで導入する。

## エンドポイント
| メソッド | パス | 内容 |
|---|---|---|
| GET | `/api/v1/sites` | 一覧。`q`（キーワード）・`type`・`period_group` で絞り込み、`page`・`per_page`（既定 10、1〜50）でページ送り |
| GET | `/api/v1/sites/{id}` | 詳細。存在しない ID は JSON の 404 |

- 絞り込みは画面版と同じ `Site` のスコープ（keyword / ofType / ofPeriodGroup）を使う。
- 不正な入力（`per_page=abc`、`per_page=51`、`q[]=x` など）は **422** と `errors`（画面版は無視して表示するが、API は誤りを返す）。
- 最終ページより後ろは 200 で `data: []`（画面版のようなリダイレクトはしない）。
- レスポンスは Laravel の API Resource（`data` / `links` / `meta`）。
- `/api/*` はエラーも常に JSON（`bootstrap/app.php` の既存設定）。
- レート制限: 1 分あたり 60 回。

## 返す項目（SiteResource）
`id, name, type, period, period_group, description, location{lat,lng}, marker_color, links{self, web}`

## アプローチ
| 案 | 判断 |
|---|---|
| A. API Resource + FormRequest + 既存スコープ再利用 | **採用**（Laravel 標準の書き方で、画面版と絞り込みの挙動がそろう） |
| B. 画面用コントローラーで `wantsJson()` 分岐 | 不採用（画面と API の入力検証の方針が違うため混ざる） |
| C. GraphQL / JSON:API パッケージ | 不採用（27 件の読み取りには過剰） |

## 私（Claude）の判断で決めた点
- バージョンを URL に入れる（`/api/v1`）。2 番で書き込み系を足しても既存の利用者を壊さないため。
- 座標は `location` にまとめる。地図ライブラリにそのまま渡しやすいため。
