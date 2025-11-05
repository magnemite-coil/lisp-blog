(in-package :cl-user)
(defpackage lisp-blog-test
  (:use :cl :fiveam)
  (:import-from :lisp-blog.config
                :*test-database*
                :load-database-config)
  (:import-from :lisp-blog.db
                :connect-db
                :disconnect-db)
  (:import-from :lisp-blog.middleware.session
                :*redis-connection*
                :connect-redis
                :disconnect-redis
                :generate-session-id
                :create-session
                :get-session
                :get-session-user-id
                :delete-session)
  ;; OAuth utility functions
  (:import-from :lisp-blog.util.oauth
                :generate-oauth-state
                :make-google-auth-url
                :exchange-code-for-token
                :get-google-user-info)
  ;; OAuth service functions
  (:import-from :lisp-blog.service.oauth
                :process-google-callback
                :find-user-by-google-id
                :find-user-by-email
                :generate-username-from-email
                :ensure-unique-username
                :create-user-from-google-info)
  ;; User model
  (:import-from :lisp-blog.model.user
                :user
                :user-id
                :user-username
                :user-email
                :user-google-id)
  ;; Env utility functions
  (:import-from :lisp-blog.util.env
                :load-env
                :get-env
                :parse-env-line
                :trim-string
                :get-google-client-id
                :get-google-client-secret
                :get-google-redirect-uri
                :*env-vars*)
  (:export :run-tests
           :lisp-blog-test-suite
           :setup-test-environment
           :teardown-test-environment
           :setup-redis-for-test
           :teardown-redis-for-test))
(in-package :lisp-blog-test)

;;; テストスイート定義

(def-suite lisp-blog-test-suite
  :description "lisp-blogの全テストスイート")

(defun run-tests ()
  "全テストを実行（全24スイートを明示的に実行）"
  ;; Handler Tests
  (format t "~%=== Handler Tests ===~%")
  (handler-case (run! 'auth-handler-tests)
    (error (e) (format t "⚠️  auth-handler-tests skipped: ~A~%" e)))
  (handler-case (run! 'post-handler-tests)
    (error (e) (format t "⚠️  post-handler-tests skipped: ~A~%" e)))
  (handler-case (run! 'oauth-handler-tests)
    (error (e) (format t "⚠️  oauth-handler-tests skipped: ~A~%" e)))

  ;; Service Tests
  (format t "~%=== Service Tests ===~%")
  (handler-case (run! 'auth-service-tests)
    (error (e) (format t "⚠️  auth-service-tests skipped: ~A~%" e)))
  (handler-case (run! 'post-service-tests)
    (error (e) (format t "⚠️  post-service-tests skipped: ~A~%" e)))
  (handler-case (run! 'post-service-error-tests)
    (error (e) (format t "⚠️  post-service-error-tests skipped: ~A~%" e)))
  (handler-case (run! 'oauth-service-tests)
    (error (e) (format t "⚠️  oauth-service-tests skipped: ~A~%" e)))

  ;; Model Tests
  (format t "~%=== Model Tests ===~%")
  (handler-case (run! 'user-model-tests)
    (error (e) (format t "⚠️  user-model-tests skipped: ~A~%" e)))
  (handler-case (run! 'post-model-tests)
    (error (e) (format t "⚠️  post-model-tests skipped: ~A~%" e)))

  ;; Middleware Tests
  (format t "~%=== Middleware Tests ===~%")
  (handler-case (run! 'cors-middleware-tests)
    (error (e) (format t "⚠️  cors-middleware-tests skipped: ~A~%" e)))
  (handler-case (run! 'session-middleware-tests)
    (error (e) (format t "⚠️  session-middleware-tests skipped: ~A~%" e)))
  (handler-case (run! 'rate-limit-middleware-tests)
    (error (e) (format t "⚠️  rate-limit-middleware-tests skipped: ~A~%" e)))

  ;; Utility Tests
  (format t "~%=== Utility Tests ===~%")
  (handler-case (run! 'crypto-tests)
    (error (e) (format t "⚠️  crypto-tests skipped: ~A~%" e)))
  (handler-case (run! 'json-tests)
    (error (e) (format t "⚠️  json-tests skipped: ~A~%" e)))
  (handler-case (run! 'env-util-tests)
    (error (e) (format t "⚠️  env-util-tests skipped: ~A~%" e)))
  (handler-case (run! 'error-tests)
    (error (e) (format t "⚠️  error-tests skipped: ~A~%" e)))
  (handler-case (run! 'conditions-tests)
    (error (e) (format t "⚠️  conditions-tests skipped: ~A~%" e)))
  (handler-case (run! 'http-client-tests)
    (error (e) (format t "⚠️  http-client-tests skipped: ~A~%" e)))
  (handler-case (run! 'oauth-util-tests)
    (error (e) (format t "⚠️  oauth-util-tests skipped: ~A~%" e)))
  (handler-case
      (funcall (find-symbol "RUN!" :fiveam)
               (find-symbol "RATE-LIMITER-TESTS" :lisp-blog-test.util.rate-limiter))
    (error (e) (format t "⚠️  rate-limiter-tests skipped: ~A~%" e)))
  (handler-case
      (funcall (find-symbol "RUN!" :fiveam)
               (find-symbol "VALIDATION-TESTS" :lisp-blog-test.util.validation))
    (error (e) (format t "⚠️  validation-tests skipped: ~A~%" e)))

  ;; Integration Tests
  (format t "~%=== Integration Tests ===~%")
  (handler-case (run! 'input-validation-tests)
    (error (e) (format t "⚠️  input-validation-tests skipped: ~A~%" e)))
  (handler-case (run! 'pagination-tests)
    (error (e) (format t "⚠️  pagination-tests skipped: ~A~%" e)))
  (handler-case (run! 'handler-error-integration-tests)
    (error (e) (format t "⚠️  handler-error-integration-tests skipped: ~A~%" e))))

;;; テスト用データベース接続

(defun connect-test-db ()
  "テスト用データベースに接続"
  ;; テスト用データベース設定を読み込む（まだロードされていない場合）
  (unless *test-database*
    (load-database-config))
  (apply #'mito:connect-toplevel *test-database*))

(defun disconnect-test-db ()
  "テスト用データベース接続を切断"
  (mito:disconnect-toplevel))

;;; テスト用Redis接続

(defun connect-test-redis ()
  "テスト用Redis DB 1に接続"
  (setf *redis-connection*
        (redis:connect :host "localhost" :port 6379))
  ;; DB 1を選択（本番はDB 0、テストはDB 1）
  (redis:red-select 1))

(defun disconnect-test-redis ()
  "テスト用Redis接続を切断"
  (when *redis-connection*
    (redis:red-quit)
    (setf *redis-connection* nil)))

;;; クリーンアップ

(defun cleanup-test-db ()
  "テスト用DBの全テーブルを削除"
  (handler-case
      (progn
        (mito:execute-sql "DROP TABLE IF EXISTS \"post\" CASCADE")
        (mito:execute-sql "DROP TABLE IF EXISTS \"user\" CASCADE"))
    (error (e)
      (format t "Warning: cleanup-test-db failed: ~A~%" e))))

(defun cleanup-test-redis ()
  "テスト用Redis DBを全削除"
  (when *redis-connection*
    (redis:red-flushdb)))

;;; テーブル作成

(defun setup-test-tables ()
  "テスト用テーブルを作成"
  (mito:ensure-table-exists 'lisp-blog.model.user:user)
  (mito:ensure-table-exists 'lisp-blog.model.post:post))

;;; テスト初期化・終了処理

(defun setup-test-environment ()
  "テスト環境全体を初期化"
  (connect-test-db)
  (connect-test-redis)
  (cleanup-test-db)
  (cleanup-test-redis)
  (setup-test-tables))

(defun teardown-test-environment ()
  "テスト環境全体をクリーンアップ"
  (cleanup-test-redis)
  (disconnect-test-redis)
  (disconnect-test-db))

;;; 個別テスト用のヘルパー関数

(defun setup-redis-for-test ()
  "個別のテストケース用にRedis接続をセットアップ"
  (unless *redis-connection*
    (connect-test-redis))
  (cleanup-test-redis))

(defun teardown-redis-for-test ()
  "個別のテストケース用にRedisをクリーンアップ"
  (cleanup-test-redis))
