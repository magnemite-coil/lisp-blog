#!/usr/bin/env bash
#
# generate-test-summary.sh - テスト結果のJSONサマリーを生成
#
# 使い方:
#   ./scripts/generate-test-summary.sh <type> <log_file> <output_file> <exit_code> <duration>
#
# 引数:
#   type        - "backend" または "frontend"
#   log_file    - テストログファイルのパス
#   output_file - 出力するJSONファイルのパス
#   exit_code   - テストの終了コード
#   duration    - 実行時間（秒）

set -e

# 色付き出力
RED='\033[0;31m'
GREEN='\033[0;32m'
NC='\033[0m' # No Color

TYPE="$1"
LOG_FILE="$2"
OUTPUT_FILE="$3"
EXIT_CODE="$4"
DURATION="$5"

# 引数チェック
if [ -z "$TYPE" ] || [ -z "$LOG_FILE" ] || [ -z "$OUTPUT_FILE" ] || [ -z "$EXIT_CODE" ] || [ -z "$DURATION" ]; then
  echo -e "${RED}❌ Error: Missing required arguments${NC}" >&2
  echo "Usage: $0 <type> <log_file> <output_file> <exit_code> <duration>" >&2
  exit 1
fi

# ログファイル存在チェック
if [ ! -f "$LOG_FILE" ]; then
  echo -e "${RED}❌ Error: Log file not found: $LOG_FILE${NC}" >&2
  exit 1
fi

# タイムスタンプ生成（macOS/Linux互換）
TIMESTAMP=$(date +%Y-%m-%dT%H:%M:%S%z)

# 結果判定
if [ "$EXIT_CODE" -eq 0 ]; then
  RESULT="pass"
else
  RESULT="fail"
fi

if [ "$TYPE" = "backend" ]; then
  # バックエンドテスト（Rove）の統計情報を抽出
  FRAMEWORK="rove"

  # テストスイート数をカウント（ソースコードからdeftest定義数を取得）
  # 注意: ログファイルではなく、testディレクトリのソースコードから取得
  TEST_SUITES=$(find test -name "*-test.lisp" -exec grep -c "^(deftest" {} \; 2>/dev/null | awk '{s+=$1} END {print s+0}')

  # テストケース成功数をカウント（ANSIカラーコードを除去してからカウント）
  # sed でカラーコードを除去し、grep -c で確実にカウント
  TEST_CASES_PASSED=$(sed 's/\x1b\[[0-9;]*m//g' "$LOG_FILE" 2>/dev/null | grep -c "✓" | head -1 || echo 0)
  # 空の場合は0に
  [ -z "$TEST_CASES_PASSED" ] && TEST_CASES_PASSED=0

  # テストケース失敗数をカウント（同様にカラーコードを除去）
  TEST_CASES_FAILED=$(sed 's/\x1b\[[0-9;]*m//g' "$LOG_FILE" 2>/dev/null | grep -c "✗" | head -1 || echo 0)
  [ -z "$TEST_CASES_FAILED" ] && TEST_CASES_FAILED=0

  # テストケーススキップ数をカウント（Roveでは○マークでスキップを表示）
  TEST_CASES_SKIPPED=$(sed 's/\x1b\[[0-9;]*m//g' "$LOG_FILE" 2>/dev/null | grep -c "○" | head -1 || echo 0)
  [ -z "$TEST_CASES_SKIPPED" ] && TEST_CASES_SKIPPED=0

  # エラーサマリーを生成
  if [ "$TEST_CASES_FAILED" -gt 0 ]; then
    ERROR_SUMMARY="\"${TEST_CASES_FAILED} test cases failed\""
  else
    ERROR_SUMMARY="null"
  fi

  # JSONを生成
  cat > "$OUTPUT_FILE" << EOF
{
  "timestamp": "${TIMESTAMP}",
  "type": "backend",
  "framework": "${FRAMEWORK}",
  "result": "${RESULT}",
  "exit_code": ${EXIT_CODE},
  "stats": {
    "test_suites": ${TEST_SUITES},
    "test_cases_passed": ${TEST_CASES_PASSED},
    "test_cases_failed": ${TEST_CASES_FAILED},
    "test_cases_skipped": ${TEST_CASES_SKIPPED}
  },
  "duration_seconds": ${DURATION},
  "log_file": "${LOG_FILE}",
  "error_summary": ${ERROR_SUMMARY}
}
EOF

elif [ "$TYPE" = "frontend" ]; then
  # フロントエンドテスト（Vitest）の統計情報を抽出
  FRAMEWORK="vitest"

  # Vitestの出力から統計情報を抽出
  # "Test Files  2 failed | 2 passed (4)" または "Test Files  4 passed (4)" → 括弧内の合計数
  TEST_SUITES=$(grep -E "Test Files" "$LOG_FILE" | tail -1 | grep -oE '\([0-9]+\)' | tr -d '()' || echo 0)

  # "Tests  30 passed (30)" → テストケース成功数
  TEST_CASES_PASSED=$(grep -E "^\s*Tests\s" "$LOG_FILE" | tail -1 | grep -oE '[0-9]+ passed' | grep -oE '^[0-9]+' || echo 0)

  # テストケース失敗数
  TEST_CASES_FAILED=$(grep -E "^\s*Tests\s" "$LOG_FILE" | tail -1 | grep -oE '[0-9]+ failed' | grep -oE '^[0-9]+' || echo 0)

  # テストケーススキップ数
  TEST_CASES_SKIPPED=$(grep -E "^\s*Tests\s" "$LOG_FILE" | tail -1 | grep -oE '[0-9]+ skipped' | grep -oE '^[0-9]+' || echo 0)

  # エラーサマリーを生成
  if [ "$TEST_CASES_FAILED" -gt 0 ]; then
    ERROR_SUMMARY="\"${TEST_CASES_FAILED} test cases failed\""
  else
    ERROR_SUMMARY="null"
  fi

  # JSONを生成
  cat > "$OUTPUT_FILE" << EOF
{
  "timestamp": "${TIMESTAMP}",
  "type": "frontend",
  "framework": "${FRAMEWORK}",
  "result": "${RESULT}",
  "exit_code": ${EXIT_CODE},
  "stats": {
    "test_suites": ${TEST_SUITES},
    "test_cases_passed": ${TEST_CASES_PASSED},
    "test_cases_failed": ${TEST_CASES_FAILED},
    "test_cases_skipped": ${TEST_CASES_SKIPPED}
  },
  "duration_seconds": ${DURATION},
  "log_file": "${LOG_FILE}",
  "error_summary": ${ERROR_SUMMARY}
}
EOF

else
  echo -e "${RED}❌ Error: Unknown type: $TYPE${NC}" >&2
  exit 1
fi

echo -e "${GREEN}✓ サマリーを生成しました: $OUTPUT_FILE${NC}"
