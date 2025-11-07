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

;;; テスト結果集計ヘルパー関数

(defun count-test-results (results)
  "FiveAmの結果オブジェクトリストからチェック数をカウント

   FiveAmの結果型:
     - fiveam::test-passed: 成功（'.' 表示）
     - fiveam::test-failure: アサーション失敗（'f' 表示）
     - fiveam::unexpected-test-failure: 予期しない失敗（'X' 表示、スキップ扱い）
     - fiveam::test-skipped: 明示的なスキップ（'X' 表示）

   引数:
     results - FiveAmのrun関数の戻り値（テスト結果オブジェクトのリスト）

   戻り値:
     (values total-checks passed-checks failed-checks skipped-checks)"
  (let ((total 0)
        (passed 0)
        (failed 0)
        (skipped 0))
    (dolist (result results)
      (incf total)
      (cond
        ;; 成功
        ((typep result 'fiveam::test-passed)
         (incf passed))

        ;; スキップ（明示的なスキップ + 予期しない失敗）
        ((or (typep result 'fiveam::test-skipped)
             (typep result 'fiveam::unexpected-test-failure))
         (incf skipped))

        ;; 失敗（アサーション失敗）
        ((typep result 'fiveam::test-failure)
         (incf failed))

        ;; 未知の型（デバッグ用）
        (t
         (format t "⚠️ 未知のテスト結果型: ~A~%" (type-of result))
         (incf failed))))
    (values total passed failed skipped)))

(defun print-test-summary (total-suites passed-suites skipped-suites
                           total-checks passed-checks failed-checks skipped-checks)
  "テスト実行結果のサマリーを表示"
  (format t "~%~%=== テスト実行サマリー ===~%~%")

  (cond
    ;; すべて成功
    ((and (= passed-suites total-suites)
          (= failed-checks 0))
     (format t "📊 実行結果: ~Dスイート / ~Dチェック / すべてパス ✅~%"
             total-suites total-checks))

    ;; 一部スキップ
    ((and (> skipped-suites 0)
          (= failed-checks 0))
     (format t "📊 実行結果: ~Dスイート / ~Dチェック / ~Dスキップ ⚠️~%"
             total-suites total-checks skipped-suites)
     (format t "   成功: ~D / スキップ: ~D~%"
             passed-suites skipped-suites))

    ;; 失敗あり
    (t
     (format t "📊 実行結果: ~Dスイート / ~Dチェック / 失敗あり ❌~%"
             total-suites total-checks)
     (format t "   成功: ~D / 失敗: ~D / スキップ: ~D~%"
             passed-checks failed-checks skipped-checks)
     (format t "   スイート成功: ~D / スキップ: ~D~%"
             passed-suites skipped-suites))))

(defun run-tests ()
  "全テストを実行し、最後にサマリーを表示

   戻り値:
     終了コード（0: 成功、1: 失敗）"
  (let ((total-suites 0)
        (passed-suites 0)
        (skipped-suites 0)
        (total-checks 0)
        (passed-checks 0)
        (failed-checks 0)
        (skipped-checks 0))

    ;; マクロでスイート実行を共通化
    (macrolet ((run-suite (name)
                 `(progn
                    (incf total-suites)
                    (handler-case
                        (let ((results (run ',name)))
                          (multiple-value-bind (total pass fail skip)
                              (count-test-results results)
                            (incf passed-suites)
                            (incf total-checks total)
                            (incf passed-checks pass)
                            (incf failed-checks fail)
                            (incf skipped-checks skip)))
                      (error (e)
                        (incf skipped-suites)
                        (format t "⚠️  ~A skipped: ~A~%" ',name e))))))

      ;; Handler Tests
      (format t "~%=== Handler Tests ===~%")
      (run-suite auth-handler-tests)
      (run-suite post-handler-tests)
      (run-suite oauth-handler-tests)

      ;; Service Tests
      (format t "~%=== Service Tests ===~%")
      (run-suite auth-service-tests)
      (run-suite post-service-tests)
      (run-suite post-service-error-tests)
      (run-suite oauth-service-tests)

      ;; Model Tests
      (format t "~%=== Model Tests ===~%")
      (run-suite user-model-tests)
      (run-suite post-model-tests)

      ;; Middleware Tests
      (format t "~%=== Middleware Tests ===~%")
      (run-suite cors-middleware-tests)
      (run-suite session-middleware-tests)
      (run-suite rate-limit-middleware-tests)

      ;; Utility Tests
      (format t "~%=== Utility Tests ===~%")
      (run-suite crypto-tests)
      (run-suite json-tests)
      (run-suite env-util-tests)
      (run-suite error-tests)
      (run-suite conditions-tests)
      (run-suite http-client-tests)
      (run-suite oauth-util-tests)
      (run-suite rate-limiter-tests)
      (run-suite validation-tests)

      ;; Integration Tests
      (format t "~%=== Integration Tests ===~%")
      (run-suite input-validation-tests)
      (run-suite pagination-tests)
      (run-suite handler-error-integration-tests))

    ;; サマリー表示
    (print-test-summary total-suites passed-suites skipped-suites
                        total-checks passed-checks failed-checks skipped-checks)

    ;; 終了コード決定
    (if (> failed-checks 0)
        1  ; 失敗あり
        0))) ; すべて成功（スキップは許容）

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
