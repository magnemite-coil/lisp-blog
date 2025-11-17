.PHONY: help test test-backend test-frontend test-ci test-watch clean logs shell-test

# デフォルトターゲット
.DEFAULT_GOAL := help

# 色付き出力
CYAN := \033[36m
RESET := \033[0m

# ログディレクトリ
LOG_DIR := var/tmp
BACKEND_LOG := $(LOG_DIR)/test-backend.log
BACKEND_SUMMARY := $(LOG_DIR)/test-backend-summary.json
FRONTEND_LOG := $(LOG_DIR)/test-frontend.log
FRONTEND_SUMMARY := $(LOG_DIR)/test-frontend-summary.json

help:  ## ヘルプメッセージを表示
	@echo "$(CYAN)lisp-blog テストコマンド$(RESET)"
	@echo ""
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | \
		awk 'BEGIN {FS = ":.*?## "}; {printf "  $(CYAN)%-20s$(RESET) %s\n", $$1, $$2}'

test: test-backend test-frontend  ## すべてのテストを実行

test-backend:  ## バックエンドテスト（Docker）
	@echo "$(CYAN)=== バックエンドテスト開始 ===$(RESET)"
	@mkdir -p $(LOG_DIR)
	@bash -c '\
		START_TIME=$$(date +%s); \
		docker compose -f docker-compose.test.yml up --build --abort-on-container-exit --exit-code-from test-runner 2>&1 | tee $(BACKEND_LOG); \
		EXIT_CODE=$${PIPESTATUS[0]}; \
		END_TIME=$$(date +%s); \
		DURATION=$$((END_TIME - START_TIME)); \
		./scripts/generate-test-summary.sh backend $(BACKEND_LOG) $(BACKEND_SUMMARY) $$EXIT_CODE $$DURATION; \
		docker compose -f docker-compose.test.yml down -v || true; \
		exit $$EXIT_CODE'
	@echo "$(CYAN)=== バックエンドテスト完了 ===$(RESET)"
	@echo "📄 ログ: $(BACKEND_LOG)"
	@echo "📊 サマリー: $(BACKEND_SUMMARY)"

test-frontend:  ## フロントエンドテスト
	@echo "$(CYAN)=== フロントエンドテスト開始 ===$(RESET)"
	@mkdir -p $(LOG_DIR)
	@bash -c '\
		START_TIME=$$(date +%s); \
		cd frontend && npm run test:run 2>&1 | tee ../$(FRONTEND_LOG); \
		EXIT_CODE=$${PIPESTATUS[0]}; \
		END_TIME=$$(date +%s); \
		DURATION=$$((END_TIME - START_TIME)); \
		cd .. && ./scripts/generate-test-summary.sh frontend $(FRONTEND_LOG) $(FRONTEND_SUMMARY) $$EXIT_CODE $$DURATION; \
		exit $$EXIT_CODE'
	@echo "$(CYAN)=== フロントエンドテスト完了 ===$(RESET)"
	@echo "📄 ログ: $(FRONTEND_LOG)"
	@echo "📊 サマリー: $(FRONTEND_SUMMARY)"

test-ci:  ## CI/CD用テスト（詳細出力、カバレッジ付き）
	@echo "$(CYAN)=== CI/CDテスト開始 ===$(RESET)"
	docker compose -f docker-compose.test.yml run --rm test-runner /app/scripts/docker-entrypoint-test.sh
	cd frontend && npm run test:coverage
	@echo "$(CYAN)=== CI/CDテスト完了 ===$(RESET)"

test-watch:  ## フロントエンドのwatch mode
	cd frontend && npm test

clean:  ## Dockerリソースをクリーンアップ
	@echo "$(CYAN)=== クリーンアップ開始 ===$(RESET)"
	docker compose -f docker-compose.test.yml down -v --remove-orphans
	@echo "$(CYAN)=== クリーンアップ完了 ===$(RESET)"

logs:  ## テストコンテナのログを表示
	docker compose -f docker-compose.test.yml logs -f test-runner

shell-test:  ## テストコンテナにシェルで接続（デバッグ用）
	docker compose -f docker-compose.test.yml run --rm test-runner /bin/bash
