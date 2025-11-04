#!/bin/bash
##
## カバレッジ測定スクリプト（全24スイート対応版）
##
## 使い方:
##   ./scripts/run-coverage.sh
##
## 環境要件:
##   - SBCL がインストールされていること
##   - Quicklisp がセットアップ済みであること
##   - PostgreSQL が起動していること（ポート 5432）
##   - Redis が起動していること（ポート 6379）
##

set -e  # エラー時に即座に終了

# 色付き出力
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
NC='\033[0m' # No Color

# スクリプトのディレクトリを取得
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
PROJECT_ROOT="$(cd "$SCRIPT_DIR/.." && pwd)"

echo -e "${BLUE}========================================${NC}"
echo -e "${BLUE}  カバレッジ測定開始${NC}"
echo -e "${BLUE}========================================${NC}"
echo ""

# 前提条件チェック
echo -e "${YELLOW}📋 前提条件チェック中...${NC}"

# PostgreSQL チェック
if ! pg_isready -h localhost -p 5432 > /dev/null 2>&1; then
    echo -e "${RED}❌ PostgreSQL が起動していません（localhost:5432）${NC}"
    echo "PostgreSQL を起動してから再実行してください。"
    exit 1
fi
echo -e "${GREEN}✓ PostgreSQL 接続確認${NC}"

# Redis チェック
if ! redis-cli ping > /dev/null 2>&1; then
    echo -e "${RED}❌ Redis が起動していません（localhost:6379）${NC}"
    echo "Redis を起動してから再実行してください。"
    exit 1
fi
echo -e "${GREEN}✓ Redis 接続確認${NC}"

# SBCL チェック
if ! command -v sbcl &> /dev/null; then
    echo -e "${RED}❌ SBCL が見つかりません${NC}"
    echo "SBCL をインストールしてください。"
    exit 1
fi
echo -e "${GREEN}✓ SBCL 確認${NC}"

echo ""

# カバレッジ測定実行
echo -e "${BLUE}🧪 カバレッジ測定を実行中...${NC}"
echo ""

cd "$PROJECT_ROOT"

# run-coverage.lisp を実行
if sbcl --script scripts/run-coverage.lisp; then
    echo ""
    echo -e "${GREEN}========================================${NC}"
    echo -e "${GREEN}  ✅ カバレッジ測定成功${NC}"
    echo -e "${GREEN}========================================${NC}"
    echo ""
    echo -e "${BLUE}📊 レポート確認方法:${NC}"
    echo ""
    echo "  open file:///tmp/coverage/cover-index.html"
    echo ""
    echo "または、ブラウザで以下のURLを開いてください:"
    echo "  file:///tmp/coverage/cover-index.html"
    echo ""

    # macOS の場合は自動でブラウザを開く
    if [[ "$OSTYPE" == "darwin"* ]]; then
        echo -e "${YELLOW}🌐 ブラウザでレポートを開きますか？ (y/N)${NC}"
        read -r response
        if [[ "$response" =~ ^[Yy]$ ]]; then
            open file:///tmp/coverage/cover-index.html
        fi
    fi

    exit 0
else
    echo ""
    echo -e "${RED}========================================${NC}"
    echo -e "${RED}  ❌ カバレッジ測定失敗${NC}"
    echo -e "${RED}========================================${NC}"
    echo ""
    echo "詳細はスクリプト出力を確認してください。"
    exit 1
fi
