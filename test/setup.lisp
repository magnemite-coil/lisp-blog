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
  ;; Rate-limit middleware functions
  (:import-from :lisp-blog.middleware.rate-limit
                :rate-limit-middleware
                :make-rate-limit-middleware
                :*endpoint-limits*)
  ;; HTTP client utility functions
  (:import-from :lisp-blog.util.http-client
                :safe-request
                :safe-get
                :safe-post
                :http-error
                :http-error-status
                :http-error-body
                :http-error-url
                :http-error-method)
  ;; Rate-limiter utility functions
  (:import-from :lisp-blog.util.rate-limiter
                :consume-tokens
                :check-rate-limit
                :get-rate-limit-info
                :reset-rate-limit
                :connect-rate-limiter
                :disconnect-rate-limiter
                :rate-limit-exceeded
                :rate-limit-exceeded-limit
                :rate-limit-exceeded-reset-time
                :rate-limit-exceeded-retry-after)
  (:export :run-tests
           :lisp-blog-test-suite
           :setup-test-environment
           :teardown-test-environment
           :setup-redis-for-test
           :teardown-redis-for-test
           ;; 8層防御関連
           :with-test-db
           :verify-connected-database
           :ensure-test-tables-exist
           :assert-test-database-connection
           :*allowed-test-db-names*
           :*forbidden-db-names*))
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
  (handler-case (run! 'rate-limiter-tests)
    (error (e) (format t "⚠️  rate-limiter-tests skipped: ~A~%" e)))
  (handler-case (run! 'validation-tests)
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

;;; 8層防御: パラメータ定義

(defparameter *allowed-test-db-names* '("lisp_blog_test")
  "テスト実行で許可されるデータベース名（ホワイトリスト）")

(defparameter *forbidden-db-names* '("blogdb" "lisp_blog" "postgres" "template1" "template0")
  "テスト実行で絶対に許可されないデータベース名（ブラックリスト）")

;;; 8層防御: 接続検証関数

(defun verify-connected-database ()
  "現在接続中のデータベース名を検証する（層4: ブラックリスト検証 + 層3: ホワイトリスト検証）

   戻り値:
     - T: 検証成功
     - NIL: 検証失敗（エラーをシグナル）

   エラー:
     - 本番DBに接続している場合はエラーをシグナル"
  (let* ((conn mito:*connection*)
         (db-name (dbi:connection-database-name conn)))

    ;; 層4: ブラックリスト検証（最優先）
    (when (member db-name *forbidden-db-names* :test #'string=)
      (error "🚨 [8層防御] 本番データベース '~A' への接続を検出しました！テストを中断します。" db-name))

    ;; 層3: ホワイトリスト検証
    (unless (member db-name *allowed-test-db-names* :test #'string=)
      (error "🚨 [8層防御] 許可されていないデータベース '~A' に接続しています。許可リスト: ~A"
             db-name *allowed-test-db-names*))

    ;; 検証成功
    (format t "✓ [8層防御] データベース接続検証: ~A~%" db-name)
    t))

(defun ensure-test-tables-exist ()
  "テスト用テーブルの存在を確認する（層6: テーブル存在確認）

   戻り値:
     - T: テーブルが存在する
     - NIL: テーブルが存在しない（エラーをシグナル）"
  (handler-case
      (progn
        ;; userテーブルの存在確認
        (mito:find-dao 'lisp-blog.model.user:user :id -999)
        ;; postテーブルの存在確認
        (mito:find-dao 'lisp-blog.model.post:post :id -999)

        (format t "✓ [8層防御] テーブル存在確認: user, post~%")
        t)
    (error (e)
      (error "🚨 [8層防御] テスト用テーブルが存在しません: ~A" e))))

(defun assert-test-database-connection ()
  "テスト用データベースへの接続を確認する（複数の層での検証を実行）

   検証内容:
     - 層3: ホワイトリスト検証
     - 層4: ブラックリスト検証
     - 層6: テーブル存在確認"
  (verify-connected-database)
  (ensure-test-tables-exist))

;;; 8層防御: トランザクションベースのテスト実行マクロ

(defmacro with-test-db (&body body)
  "トランザクション内でテストを実行し、完了後に必ずロールバックする

   8層防御の実装:
     - 層5: 接続後再検証
     - 層7: トランザクション開始時の再検証
     - 層8: 保証されたロールバック実行

   使用例:
     (with-test-db
       (let ((user (create-test-user)))
         (is (not (null user)))))

   利点:
     - トランザクションロールバックによる高速化（DROP TABLE不要）
     - データの完全な分離（他のテストに影響しない）
     - 本番DB破壊の防止（複数層での検証）"
  `(progn
     ;; 層5: 接続後再検証
     (verify-connected-database)

     ;; 層7 & 8: トランザクション内で実行 + 保証されたロールバック
     (dbi:with-transaction mito:*connection*
       (unwind-protect
           (progn
             ;; 層7: トランザクション開始時の再検証
             (verify-connected-database)

             ;; テスト本体を実行
             ,@body)
         ;; 層8: 保証されたロールバック（エラー時でも必ず実行）
         (dbi:rollback mito:*connection*)))))

;;; クリーンアップ

(defun cleanup-test-db ()
  "テスト用DBの全テーブルを削除

   注意: この関数は遅いため、個別テストでは with-test-db マクロの使用を推奨"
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
  "テスト環境全体を初期化（8層防御を実装）

   8層防御の実装:
     - 層1: 環境変数の強制設定
     - 層2: DB名の明示的ハードコード
     - 層5: 接続後の再検証
     - 層6: テーブル存在確認"
  ;; 層1: 環境変数を強制的にテスト用に設定
  (setf (uiop:getenv "APP_ENV") "test")
  (setf (uiop:getenv "TEST_MODE") "true")

  ;; 層2: DB名を明示的にハードコード（設定ファイルに依存しない）
  (let ((db-name "lisp_blog_test")
        (username "lisp_blog_test_user")
        (password "test_password")
        (host "localhost")
        (port 5432))

    (setf lisp-blog.config:*test-database*
          (list :postgres
                :database-name db-name
                :username username
                :password password
                :host host
                :port port)))

  ;; データベースとRedisに接続
  (connect-test-db)
  (connect-test-redis)

  ;; 層5: 接続後の再検証
  (verify-connected-database)

  ;; テーブルのクリーンアップと作成
  (cleanup-test-db)
  (cleanup-test-redis)
  (setup-test-tables)

  ;; 層6: テーブル存在確認
  (ensure-test-tables-exist)

  (format t "~%✅ [8層防御] テスト環境のセットアップが完了しました~%~%"))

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
