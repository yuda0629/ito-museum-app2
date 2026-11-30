locals {
  container_name = "app"
  container_port = 7860
  https_enabled  = var.certificate_arn != ""
}

data "aws_ecr_repository" "app" {
  name = var.ecr_repository_name
}

resource "aws_ecs_cluster" "app" {
  name = var.name

  # Container Insights は追加料金がかかるので無効。
  setting {
    name  = "containerInsights"
    value = "disabled"
  }

  lifecycle {
    precondition {
      condition     = var.acknowledge_monthly_cost
      error_message = "この構成は月 35〜45 ドル程度かかります。理解したうえで -var acknowledge_monthly_cost=true を付けてください。"
    }
  }
}

resource "aws_cloudwatch_log_group" "app" {
  name              = "/ecs/${var.name}"
  retention_in_days = var.log_retention_days
}

# --- APP_KEY は SSM パラメータストア（標準パラメータは無料）に暗号化して置く ----------

resource "random_bytes" "app_key" {
  length = 32
}

resource "aws_ssm_parameter" "app_key" {
  name  = "/${var.name}/APP_KEY"
  type  = "SecureString"
  value = "base64:${random_bytes.app_key.base64}"
}

# --- タスク実行ロール（イメージ取得・ログ送信・APP_KEY の読み出し） ----------------------

resource "aws_iam_role" "execution" {
  name = "${var.name}-execution"

  assume_role_policy = jsonencode({
    Version = "2012-10-17"
    Statement = [{
      Effect    = "Allow"
      Principal = { Service = "ecs-tasks.amazonaws.com" }
      Action    = "sts:AssumeRole"
    }]
  })
}

resource "aws_iam_role_policy_attachment" "execution" {
  role       = aws_iam_role.execution.name
  policy_arn = "arn:aws:iam::aws:policy/service-role/AmazonECSTaskExecutionRolePolicy"
}

resource "aws_iam_role_policy" "read_app_key" {
  name = "read-app-key"
  role = aws_iam_role.execution.id

  policy = jsonencode({
    Version = "2012-10-17"
    Statement = [{
      Effect   = "Allow"
      Action   = ["ssm:GetParameters"]
      Resource = aws_ssm_parameter.app_key.arn
    }]
  })
}

# --- タスク定義とサービス ------------------------------------------------------------

resource "aws_ecs_task_definition" "app" {
  family                   = var.name
  requires_compatibilities = ["FARGATE"]
  network_mode             = "awsvpc"
  cpu                      = var.cpu
  memory                   = var.memory
  execution_role_arn       = aws_iam_role.execution.arn

  runtime_platform {
    operating_system_family = "LINUX"
    cpu_architecture        = "ARM64" # Apple Silicon でビルドしたイメージをそのまま使う
  }

  # /tmp 以外を読み取り専用にするため、/tmp だけ書き込める領域を用意する
  # （Laravel のキャッシュは Dockerfile の設定で /tmp に置かれる）。
  volume {
    name = "tmp"
  }

  container_definitions = jsonencode([{
    name                   = local.container_name
    image                  = "${data.aws_ecr_repository.app.repository_url}:${var.image_tag}"
    essential              = true
    readonlyRootFilesystem = true

    portMappings = [{
      containerPort = local.container_port
      protocol      = "tcp"
    }]

    mountPoints = [{
      sourceVolume  = "tmp"
      containerPath = "/tmp"
      readOnly      = false
    }]

    environment = [
      { name = "PORT", value = tostring(local.container_port) },
      { name = "PHP_CLI_SERVER_WORKERS", value = "4" },
    ]

    secrets = [
      { name = "APP_KEY", valueFrom = aws_ssm_parameter.app_key.arn },
    ]

    logConfiguration = {
      logDriver = "awslogs"
      options = {
        awslogs-group         = aws_cloudwatch_log_group.app.name
        awslogs-region        = var.region
        awslogs-stream-prefix = "app"
      }
    }
  }])
}

resource "aws_ecs_service" "app" {
  name            = var.name
  cluster         = aws_ecs_cluster.app.id
  task_definition = aws_ecs_task_definition.app.arn
  desired_count   = var.desired_count
  launch_type     = "FARGATE"

  health_check_grace_period_seconds = 60

  network_configuration {
    subnets          = data.aws_subnets.default.ids
    security_groups  = [aws_security_group.task.id]
    assign_public_ip = true # NAT ゲートウェイなしで ECR からイメージを取得するため
  }

  load_balancer {
    target_group_arn = aws_lb_target_group.app.arn
    container_name   = local.container_name
    container_port   = local.container_port
  }

  # 新しいタスクが起動に失敗したら自動で元に戻す。
  deployment_circuit_breaker {
    enable   = true
    rollback = true
  }

  depends_on = [aws_lb_listener.http_forward, aws_lb_listener.https]
}
