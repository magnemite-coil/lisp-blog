#!/bin/bash
set -e

echo "=== Docker Test Environment ==="
echo "TEST_DB_HOST: ${TEST_DB_HOST}"
echo "TEST_REDIS_HOST: ${TEST_REDIS_HOST}"
echo ""

# Quicklispの更新（オプション）
# sbcl --eval '(ql:update-all-dists :prompt nil)' --quit

# lisp-blog-testシステムのロード
echo "=== Loading lisp-blog-test ==="
sbcl --noinform --non-interactive \
     --eval '(push #P"/app/" asdf:*central-registry*)' \
     --eval '(ql:quickload :lisp-blog-test :silent t)' \
     --quit

# Roveでテスト実行
echo ""
echo "=== Running Rove Tests ==="
sbcl --noinform --non-interactive \
     --eval '(push #P"/app/" asdf:*central-registry*)' \
     --eval '(ql:quickload :lisp-blog-test :silent t)' \
     --eval '(in-package :lisp-blog-test)' \
     --eval '(format t "~%=== Setting up test environment ===~%")' \
     --eval '(setup-test-environment)' \
     --eval '(format t "~%=== Running all tests (Rove) ===~%")' \
     --eval '(let ((result (rove:run :lisp-blog-test :style :spec)))
               (format t "~%=== Cleanup ===~%")
               (teardown-test-environment)
               (sb-ext:exit :code (if result 0 1)))'
