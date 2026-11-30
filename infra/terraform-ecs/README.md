# ECS（Fargate）版の Terraform（未適用）

Laravel 版を、AWS Lambda ではなく **ECS on Fargate + ALB** で常時起動する構成です。
費用がかかるため **apply していません**。コードと構成図だけを用意し、必要なときに作って、使い終わったら消せるようにしています。
いま公開しているのは Lambda 版（`../terraform/`）で、この構成とは state も別です。

```mermaid
flowchart LR
    user(["閲覧者・API 利用者"])

    subgraph aws["AWS（ap-southeast-2・既定の VPC）"]
        direction LR
        alb["ALB<br/>HTTP（証明書があれば HTTPS）"]

        subgraph ecs["ECS クラスター"]
            task["Fargate タスク（arm64）<br/>Laravel 13＋SQLite（読み取り専用）<br/>/tmp だけ書き込み可"]
        end

        ecr["ECR<br/>Lambda 版と同じイメージ"]
        ssm["SSM パラメータストア<br/>APP_KEY（暗号化）"]
        logs["CloudWatch Logs（14 日）"]

        alb -- "7860 番だけ許可" --> task
        ecr -- "イメージ" --> task
        ssm -- "起動時に注入" --> task
        task --> logs
    end

    user -- "HTTP / HTTPS" --> alb
```

## 作られるもの（18 リソース）

| 種類 | 内容 |
|---|---|
| ネットワーク | ALB 用とタスク用のセキュリティグループ。タスクへは ALB からの 7860 番だけ通す。NAT ゲートウェイは使わない |
| ALB | ターゲットグループ（ヘルスチェックは Laravel 標準の `/up`）とリスナー。`certificate_arn` を渡すと HTTPS と HTTP→HTTPS リダイレクト |
| ECS | クラスター（Container Insights は無効）、タスク定義（0.25 vCPU・512 MiB・arm64・`/tmp` 以外は読み取り専用）、サービス（起動失敗時は自動ロールバック） |
| 秘密情報 | `APP_KEY` を SSM パラメータストアの SecureString に置き、タスク起動時に環境変数として渡す |
| IAM | タスク実行ロール（イメージ取得・ログ送信・`APP_KEY` の読み出しだけ） |
| ログ | CloudWatch Logs（14 日で削除） |

## 費用の目安（シドニー、常時 1 タスク）

| 項目 | 月額の目安 |
|---|---|
| ALB（時間料金＋LCU） | 約 20 ドル |
| Fargate（0.25 vCPU・0.5 GB・arm64） | 約 9 ドル |
| パブリック IPv4（ALB 3 つ＋タスク 1 つ） | 約 15 ドル |
| CloudWatch Logs・SSM（標準パラメータ） | ほぼ 0 ドル |
| **合計** | **約 35〜45 ドル** |

料金は変わるので、作る前に AWS の料金ページで確認してください。

## 使い方

うっかり課金しないよう、`acknowledge_monthly_cost=true` を付けないと plan の段階で止まります。

```bash
cd infra/terraform-ecs
aws login --region ap-southeast-2
terraform init
terraform plan  -var acknowledge_monthly_cost=true    # 作られるものの確認（費用はかからない）
terraform apply -var acknowledge_monthly_cost=true    # ここから課金が始まる
terraform output url                                   # http://〜.elb.amazonaws.com（/sites を付けて開く）
terraform destroy -var acknowledge_monthly_cost=true  # 使い終わったら必ず消す
```

- イメージは Lambda 版と同じ ECR のもの（`latest`）を使います。更新は README の手順で push したあと、
  `aws ecs update-service --cluster ito-museum-ecs --service ito-museum-ecs --force-new-deployment` で入れ替えます。
- 独自ドメインがある場合は、ACM で証明書を作り `-var certificate_arn=arn:aws:acm:...` を渡すと HTTPS になります。

## Lambda 版との違い

| | Lambda 版（公開中） | ECS 版（この構成） |
|---|---|---|
| 起動 | リクエストがあるときだけ（最初の 1 回は数秒） | 常時起動（待ち時間なし） |
| HTTPS | 関数 URL に最初から付く | 独自ドメインと証明書が必要 |
| 費用 | ほぼ 0 円 | 月 35〜45 ドル前後 |
| 向いている用途 | アクセスの少ないポートフォリオ | 常に速く応答したい本番サービス |
