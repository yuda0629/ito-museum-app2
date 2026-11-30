# Laravel 版を AWS Lambda（コンテナイメージ）で公開する構成。
# いずれも手作業で作ったものを imports.tf で取り込み、以後はこのコードで管理する。

data "aws_caller_identity" "current" {}

# --- コンテナイメージ ---------------------------------------------------------------

resource "aws_ecr_repository" "app" {
  name                 = var.name
  image_tag_mutability = "MUTABLE"

  image_scanning_configuration {
    scan_on_push = false
  }

  encryption_configuration {
    encryption_type = "AES256"
  }
}

# --- Lambda の実行ロール（CloudWatch Logs への書き込みだけ） -------------------------

resource "aws_iam_role" "lambda" {
  name = "${var.name}-lambda"

  assume_role_policy = jsonencode({
    Version = "2012-10-17"
    Statement = [{
      Effect    = "Allow"
      Principal = { Service = "lambda.amazonaws.com" }
      Action    = "sts:AssumeRole"
    }]
  })
}

resource "aws_iam_role_policy_attachment" "lambda_logs" {
  role       = aws_iam_role.lambda.name
  policy_arn = "arn:aws:iam::aws:policy/service-role/AWSLambdaBasicExecutionRole"
}

resource "aws_cloudwatch_log_group" "lambda" {
  name              = "/aws/lambda/${var.name}"
  retention_in_days = var.log_retention_days
}

# --- Lambda 本体 -----------------------------------------------------------------------

# Laravel の暗号化キー。値は Terraform の state にだけ残る（state は Git に含めない）。
resource "random_bytes" "app_key" {
  length = 32
}

resource "aws_lambda_function" "app" {
  function_name = var.name
  role          = aws_iam_role.lambda.arn
  package_type  = "Image"
  architectures = ["arm64"]
  memory_size   = 512 # 無料プランの上限
  timeout       = 30

  # イメージの更新は README の手順（docker push → update-function-code）で行うので、
  # Terraform は作成時の値だけを持ち、以後の差し替えは無視する。
  image_uri = "${aws_ecr_repository.app.repository_url}:latest"

  environment {
    variables = {
      APP_KEY                = "base64:${random_bytes.app_key.base64}"
      PHP_CLI_SERVER_WORKERS = "1"
    }
  }

  logging_config {
    log_format = "Text"
    log_group  = aws_cloudwatch_log_group.lambda.name
  }

  lifecycle {
    ignore_changes = [image_uri]
  }

  depends_on = [aws_iam_role_policy_attachment.lambda_logs]
}

# --- 公開用の HTTPS URL（認証なし） ----------------------------------------------------

resource "aws_lambda_function_url" "app" {
  function_name      = aws_lambda_function.app.function_name
  authorization_type = "NONE"
}

# 認証なしの関数 URL には、2025 年 10 月以降この 2 つの許可が両方必要。
resource "aws_lambda_permission" "public_url" {
  statement_id           = "public-url"
  action                 = "lambda:InvokeFunctionUrl"
  function_name          = aws_lambda_function.app.function_name
  principal              = "*"
  function_url_auth_type = "NONE"
}

resource "aws_lambda_permission" "public_url_invoke" {
  statement_id             = "public-url-invoke"
  action                   = "lambda:InvokeFunction"
  function_name            = aws_lambda_function.app.function_name
  principal                = "*"
  invoked_via_function_url = true
}

# --- 予算アラート ----------------------------------------------------------------------

resource "aws_budgets_budget" "monthly" {
  name         = "ito-museum-monthly-1usd"
  budget_type  = "COST"
  limit_amount = tostring(var.budget_limit_usd)
  limit_unit   = "USD"
  time_unit    = "MONTHLY"

  # 無料プランではクレジットで相殺されて実費が 0 になるため、クレジットを含めると
  # アラートが鳴らない。クレジットを差し引く前の利用額で判定する。
  cost_types {
    include_credit = false
  }

  notification {
    notification_type          = "ACTUAL"
    comparison_operator        = "GREATER_THAN"
    threshold                  = 50
    threshold_type             = "PERCENTAGE"
    subscriber_email_addresses = [var.budget_email]
  }

  notification {
    notification_type          = "FORECASTED"
    comparison_operator        = "GREATER_THAN"
    threshold                  = 100
    threshold_type             = "PERCENTAGE"
    subscriber_email_addresses = [var.budget_email]
  }
}
