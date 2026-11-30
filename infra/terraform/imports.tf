# 手作業で作った既存のリソースを Terraform の管理下に取り込む（最初の apply で一度だけ働く）。

import {
  to = aws_ecr_repository.app
  id = var.name
}

import {
  to = aws_iam_role.lambda
  id = "${var.name}-lambda"
}

import {
  to = aws_iam_role_policy_attachment.lambda_logs
  id = "${var.name}-lambda/arn:aws:iam::aws:policy/service-role/AWSLambdaBasicExecutionRole"
}

import {
  to = aws_cloudwatch_log_group.lambda
  id = "/aws/lambda/${var.name}"
}

import {
  to = aws_lambda_function.app
  id = var.name
}

import {
  to = aws_lambda_function_url.app
  id = var.name
}

import {
  to = aws_lambda_permission.public_url
  id = "${var.name}/public-url"
}

import {
  to = aws_lambda_permission.public_url_invoke
  id = "${var.name}/public-url-invoke"
}

import {
  to = aws_budgets_budget.monthly
  id = "${data.aws_caller_identity.current.account_id}:ito-museum-monthly-1usd"
}
