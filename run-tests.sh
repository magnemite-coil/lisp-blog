#!/bin/bash
#
# run-tests.sh - テスト実行スクリプト（改良版）
#
# 使い方:
#   ./run-tests.sh          # 全テストを実行
#   ./run-tests.sh -v       # 詳細モード（全出力を表示）
#   ./run-tests.sh --check  # 環境チェックのみ実行
#

set -e

VERBOSE=0
CHECK_ONLY=0

# 色定義
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

# オプション解析
while [[ $# -gt 0 ]]; do
  case $1 in
    -v)
      VERBOSE=1
      shift
      ;;
    --check)
      CHECK_ONLY=1
      shift
      ;;
    *)
      echo "Usage: $0 [-v] [--check]" >&2
      exit 1
      ;;
  esac
done

# =====================================================
# 環境チェック関数
# =====================================================

check_postgres() {
  echo -n "PostgreSQL接続確認... "
  if psql -lqt 2>/dev/null | cut -d \| -f 1 | grep -qw lisp_blog_test; then
    echo -e "${GREEN}✓${NC} lisp_blog_test データベースが存在します"
    return 0
  else
    echo -e "${RED}✗${NC} lisp_blog_test データベースが存在しません"
    echo ""
    echo "以下のコマンドでテスト用データベースを作成してください:"
    echo "  createdb -U bloguser lisp_blog_test"
    echo "  psql -U bloguser -d postgres -c \"CREATE USER lisp_blog_test_user WITH PASSWORD 'test_password';\""
    echo "  psql -U bloguser -d lisp_blog_test -c 'GRANT ALL ON SCHEMA public TO lisp_blog_test_user;'"
    return 1
  fi
}

check_redis() {
  echo -n "Redis接続確認... "
  if redis-cli ping >/dev/null 2>&1; then
    echo -e "${GREEN}✓${NC} Redisサーバーが起動しています"
    return 0
  else
    echo -e "${RED}✗${NC} Redisサーバーが起動していません"
    echo ""
    echo "以下のコマンドでRedisを起動してください:"
    echo "  redis-server"
    return 1
  fi
}

check_env_file() {
  echo -n ".envファイル確認... "
  if [ -f .env ]; then
    echo -e "${GREEN}✓${NC} .envファイルが存在します"

    # テスト用環境変数の確認
    if grep -q "^TEST_DB_NAME=" .env 2>/dev/null; then
      echo -e "  ${GREEN}✓${NC} TEST_DB_NAME が定義されています"
    else
      echo -e "  ${YELLOW}⚠${NC}  TEST_DB_NAME が定義されていません（デフォルト値を使用）"
    fi

    return 0
  else
    echo -e "${YELLOW}⚠${NC}  .envファイルが存在しません"
    echo ""
    echo ".env.example をコピーして .env を作成してください:"
    echo "  cp .env.example .env"
    return 1
  fi
}

check_sbcl() {
  echo -n "SBCL確認... "
  if command -v sbcl >/dev/null 2>&1; then
    echo -e "${GREEN}✓${NC} SBCLがインストールされています"
    return 0
  else
    echo -e "${RED}✗${NC} SBCLがインストールされていません"
    return 1
  fi
}

# =====================================================
# 環境チェック実行
# =====================================================

echo "=== テスト環境チェック ==="
echo ""

CHECKS_PASSED=0
CHECKS_TOTAL=4

check_sbcl && ((CHECKS_PASSED++)) || true
check_postgres && ((CHECKS_PASSED++)) || true
check_redis && ((CHECKS_PASSED++)) || true
check_env_file && ((CHECKS_PASSED++)) || true

echo ""
echo "チェック結果: ${CHECKS_PASSED}/${CHECKS_TOTAL} 成功"

if [ $CHECKS_PASSED -ne $CHECKS_TOTAL ]; then
  echo -e "${RED}環境チェックに失敗しました。上記のエラーを修正してください。${NC}"
  exit 1
fi

if [ $CHECK_ONLY -eq 1 ]; then
  echo -e "${GREEN}環境チェックが完了しました。テストを実行できます。${NC}"
  exit 0
fi

# =====================================================
# テスト実行
# =====================================================

# 一時ファイル作成
TEST_SCRIPT=$(mktemp /tmp/run-lisp-blog-tests.XXXXXX.lisp)
TEST_OUTPUT=$(mktemp /tmp/test-output.XXXXXX.txt)

cat > "$TEST_SCRIPT" << 'EOF'
(ql:quickload :lisp-blog-test :silent t)
(in-package :lisp-blog-test)

;; テスト環境セットアップ
(format t "~%=== Setting up test environment ===~%")
(setup-test-environment)

;; Roveでテスト実行
(format t "~%=== Running all tests (Rove) ===~%")
(let ((result (rove:run :lisp-blog-test :style :spec)))
  ;; クリーンアップ
  (format t "~%=== Cleanup ===~%")
  (teardown-test-environment)

  ;; Roveの結果に応じて終了コードを決定
  ;; resultがnilなら失敗、tなら成功
  (sb-ext:exit :code (if result 0 1)))
EOF

echo ""
echo "=== テスト実行開始 (Rove) ==="
echo ""

if [ $VERBOSE -eq 1 ]; then
  # 詳細モード: 全出力を表示（統計情報収集のため、出力をファイルにも保存）
  sbcl --noinform --load "$TEST_SCRIPT" 2>&1 | tee "$TEST_OUTPUT"
  EXIT_CODE=${PIPESTATUS[0]}
else
  # 通常モード: 出力をファイルとコンソールの両方に表示
  sbcl --noinform --load "$TEST_SCRIPT" 2>&1 | tee "$TEST_OUTPUT"
  EXIT_CODE=${PIPESTATUS[0]}
fi

# =====================================================
# 統計情報の収集・サマリー表示
# =====================================================

echo ""
echo "=== テスト実行サマリー ==="
echo ""

# タイムスタンプを表示
echo "⏰ 実行日時: $(date '+%Y-%m-%d %H:%M:%S')"

# 最新のコミットメッセージを表示（エラー時は "(Git情報なし)" を表示）
COMMIT_MSG=$(git log -1 --pretty=format:'%s' 2>/dev/null || echo "(Git情報なし)")
echo "📝 最新コミット: ${COMMIT_MSG}"

echo ""

# テストスイート数を取得（静的カウント）
SUITE_COUNT=$(find test -name "*-test.lisp" -exec grep -c "^(deftest" {} \; 2>/dev/null | awk '{s+=$1} END {print s}')

# テストケース数を取得（Rove出力をパース）
# ANSIカラーコードを含む"✓"をカウント
if [ -f "$TEST_OUTPUT" ]; then
  # カラーコード付きの✓マーク: ESC[32m✓ESC[0m
  CHECK_COUNT=$(grep -o $'\e\[32m✓\e\[0m' "$TEST_OUTPUT" 2>/dev/null | wc -l | tr -d ' ')

  # カウントが0または空の場合、別のパターンも試す
  if [ -z "$CHECK_COUNT" ] || [ "$CHECK_COUNT" = "0" ]; then
    # 単純な✓マークもカウント（カラーコードなし）
    CHECK_COUNT=$(grep -o "✓" "$TEST_OUTPUT" 2>/dev/null | wc -l | tr -d ' ')
  fi

  # それでも取得できない場合
  if [ -z "$CHECK_COUNT" ] || [ "$CHECK_COUNT" = "0" ]; then
    CHECK_COUNT="(集計不可)"
  fi
else
  CHECK_COUNT="(集計不可)"
fi

# サマリー表示
echo "📊 実行結果:"
echo "  - テストスイート: ${SUITE_COUNT}件"
echo "  - テストケース: ${CHECK_COUNT}件"

# 一時ファイル削除
rm -f "$TEST_SCRIPT"
rm -f "$TEST_OUTPUT"

echo ""
if [ $EXIT_CODE -eq 0 ]; then
  echo -e "${GREEN}✅ すべてのテストが成功しました${NC}"
else
  echo -e "${RED}❌ テストが失敗しました (終了コード: $EXIT_CODE)${NC}"
fi

exit $EXIT_CODE
