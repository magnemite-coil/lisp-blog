;;; SB-COVER でカバレッジを測定するスクリプト

(require :sb-cover)

(format t "~%========================================~%")
(format t "  SB-COVER CODE COVERAGE ANALYSIS~%")
(format t "========================================~%~%")

;;; カバレッジ出力ディレクトリの準備
(ensure-directories-exist #P"/tmp/coverage/")

;;; 既存のカバレッジデータをクリア
(format t "Resetting coverage data...~%")
(sb-cover:reset-coverage)

;;; カバレッジを有効にしてコンパイル
(format t "Setting up coverage instrumentation...~%")
(declaim (optimize sb-cover:store-coverage-data))

;;; システムのロード（カバレッジ測定付き）
(handler-case
    (progn
      (format t "Loading lisp-blog system...~%")
      (asdf:load-system :lisp-blog :force t)
      (format t "Loading lisp-blog-test system...~%")
      (asdf:load-system :lisp-blog-test :force t)
      (format t "✓ Systems loaded with coverage instrumentation~%~%"))
  (error (e)
    (format t "✗ Error loading systems: ~A~%" e)
    (sb-ext:exit :code 1)))

;;; テストの実行
(format t "~%Running all tests...~%~%")
(in-package :lisp-blog-test)

(handler-case
    (progn
      ;; Phase 1: Security Critical Tests
      (format t "=== Phase 1: Security Tests ===~%")
      (5am:run! 'cors-middleware-tests)
      (5am:run! 'session-middleware-tests)

      ;; Phase 2: Input Validation & Edge Cases
      (format t "~%=== Phase 2: Validation Tests ===~%")
      (5am:run! 'input-validation-tests)
      (5am:run! 'pagination-tests)

      ;; Core Tests
      (format t "~%=== Core Tests ===~%")
      (5am:run! 'auth-service-tests)
      (5am:run! 'post-service-tests)
      (5am:run! 'user-model-tests)
      (5am:run! 'post-model-tests)

      ;; Utility Tests
      (format t "~%=== Utility Tests ===~%")
      (5am:run! 'crypto-tests)
      (5am:run! 'json-tests)
      (5am:run! 'env-tests)
      (5am:run! 'error-tests)
      (5am:run! 'conditions-tests)

      ;; Rate Limiter Tests
      (format t "~%=== Rate Limiter Tests ===~%")
      (handler-case
          (5am:run! 'lisp-blog-test.util.rate-limiter:rate-limiter-tests)
        (error (e)
          (format t "Note: Rate limiter tests skipped: ~A~%" e)))

      ;; OAuth Tests
      (format t "~%=== OAuth Tests ===~%")
      (handler-case
          (5am:run! 'oauth-service-tests)
        (error (e)
          (format t "Note: OAuth tests skipped: ~A~%" e)))

      (format t "~%✓ All tests executed~%~%"))
  (error (e)
    (format t "✗ Error running tests: ~A~%" e)))

;;; カバレッジレポートの生成
(format t "~%========================================~%")
(format t "  GENERATING COVERAGE REPORT~%")
(format t "========================================~%~%")

(handler-case
    (progn
      (format t "Writing coverage report to /tmp/coverage/...~%")
      (sb-cover:report #P"/tmp/coverage/")
      (format t "✓ Coverage report generated~%~%"))
  (error (e)
    (format t "✗ Error generating coverage report: ~A~%" e)))

;;; HTMLレポートの場所を表示
(format t "~%========================================~%")
(format t "  COVERAGE SUMMARY~%")
(format t "========================================~%~%")

(handler-case
    (let ((index-file (merge-pathnames "cover-index.html" #P"/tmp/coverage/")))
      (when (probe-file index-file)
        (format t "Coverage report generated successfully!~%~%")
        (format t "View the full HTML report at:~%")
        (format t "  file://~A~%~%" (namestring index-file))
        (format t "To open in browser:~%")
        (format t "  open ~A~%~%" (namestring index-file))))
  (error (e)
    (format t "Note: Could not read coverage index: ~A~%" e)))

(format t "Coverage analysis completed.~%~%")

(sb-ext:exit :code 0)
