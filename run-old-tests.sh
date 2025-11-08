#!/bin/bash
#
# run-old-tests.sh - FiveAmテスト実行スクリプト（参照専用）
#
# このスクリプトはold_test/にあるFiveAm版のテストを実行します。
# Roveへの移行が完了するまでの参照・比較用です。
#
# 使い方:
#   ./run-old-tests.sh          # FiveAm版テストを実行
#

set -e

# 色定義
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
NC='\033[0m' # No Color

echo "=== FiveAm版テスト実行 (参照専用) ==="
echo ""
echo "注意: このスクリプトはRove移行の参照用です。"
echo "通常は ./run-tests.sh を使用してください。"
echo ""

# 一時ファイル作成
TEST_SCRIPT=$(mktemp /tmp/run-old-tests.XXXXXX.lisp)

cat > "$TEST_SCRIPT" << 'EOF'
(ql:quickload :lisp-blog-old-test :silent t)
(in-package :lisp-blog-test)

;; テスト環境セットアップ
(format t "~%=== Setting up test environment (FiveAm) ===~%")
(setup-test-environment)

;; crypto-testのみ実行（パイロット移行の比較用）
(format t "~%=== Running crypto-tests (FiveAm) ===~%")
(let ((results (5am:run 'crypto-tests)))
  ;; 結果表示
  (format t "~%~%=== テスト結果 (FiveAm) ===~%")

  (let ((total 0)
        (passed 0))
    (dolist (result results)
      (incf total)
      (when (typep result '5am::test-passed)
        (incf passed)))

    (format t "Total: ~D, Passed: ~D~%" total passed)

    ;; クリーンアップ
    (format t "~%=== Cleanup ===~%")
    (teardown-test-environment)

    ;; 終了コード決定
    (sb-ext:exit :code (if (= passed total) 0 1))))
EOF

echo "=== テスト実行開始 (FiveAm) ==="
echo ""

sbcl --noinform --load "$TEST_SCRIPT"
EXIT_CODE=$?

# 一時ファイル削除
rm -f "$TEST_SCRIPT"

echo ""
if [ $EXIT_CODE -eq 0 ]; then
  echo -e "${GREEN}✅ FiveAm版テストが成功しました${NC}"
else
  echo -e "${RED}❌ FiveAm版テストが失敗しました (終了コード: $EXIT_CODE)${NC}"
fi

exit $EXIT_CODE
