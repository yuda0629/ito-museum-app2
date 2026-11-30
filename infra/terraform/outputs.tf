output "function_url" {
  description = "公開 URL（末尾に sites を付けて開く）"
  value       = aws_lambda_function_url.app.function_url
}

output "ecr_repository_url" {
  description = "イメージの push 先"
  value       = aws_ecr_repository.app.repository_url
}
