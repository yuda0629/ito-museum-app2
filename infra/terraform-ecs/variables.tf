variable "acknowledge_monthly_cost" {
  description = <<-EOT
    この構成は常時起動の ALB と Fargate タスクを作るため、月 35〜45 ドル程度かかる。
    理解したうえで true にしたときだけ plan / apply できる（うっかり課金の防止）。
  EOT
  type        = bool
  default     = false
}

variable "region" {
  description = "AWS のリージョン"
  type        = string
  default     = "ap-southeast-2"
}

variable "name" {
  description = "リソース名の接頭辞"
  type        = string
  default     = "ito-museum-ecs"
}

variable "ecr_repository_name" {
  description = "イメージを取得する ECR リポジトリ（Lambda 版と共用）"
  type        = string
  default     = "ito-museum-laravel"
}

variable "image_tag" {
  description = "デプロイするイメージのタグ"
  type        = string
  default     = "latest"
}

variable "cpu" {
  description = "タスクの CPU（256 = 0.25 vCPU）"
  type        = number
  default     = 256
}

variable "memory" {
  description = "タスクのメモリ（MiB）"
  type        = number
  default     = 512
}

variable "desired_count" {
  description = "起動しておくタスク数"
  type        = number
  default     = 1
}

variable "certificate_arn" {
  description = "HTTPS 用の ACM 証明書 ARN（独自ドメインがある場合）。空なら HTTP だけで公開する"
  type        = string
  default     = ""
}

variable "log_retention_days" {
  description = "コンテナのログを残す日数"
  type        = number
  default     = 14
}
