variable "region" {
  description = "AWS のリージョン（無料プランのプロジェクトがシドニーで作られているため ap-southeast-2）"
  type        = string
  default     = "ap-southeast-2"
}

variable "name" {
  description = "リソース名の接頭辞"
  type        = string
  default     = "ito-museum-laravel"
}

variable "budget_email" {
  description = "予算アラートの送り先メールアドレス（terraform.tfvars に書き、Git には含めない）"
  type        = string
}

variable "budget_limit_usd" {
  description = "1 か月の予算（USD）。クレジットで相殺される前の利用額で判定する"
  type        = number
  default     = 1
}

variable "log_retention_days" {
  description = "Lambda のログを残す日数"
  type        = number
  default     = 14
}
