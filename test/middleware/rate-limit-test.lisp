(in-package :cl-user)
(defpackage lisp-blog-test.middleware.rate-limit
  (:use :cl :fiveam)
  (:import-from :lisp-blog.middleware.rate-limit
                :rate-limit-middleware
                :make-rate-limit-middleware
                :*endpoint-limits*)
  (:import-from :lisp-blog.util.rate-limiter
                :connect-rate-limiter
                :disconnect-rate-limiter
                :reset-rate-limit))
(in-package :lisp-blog-test.middleware.rate-limit)

;;; テストスイート定義

(def-suite rate-limit-middleware-tests
  :description "レート制限ミドルウェアのテスト"
  :in lisp-blog-test:lisp-blog-test-suite)

(in-suite rate-limit-middleware-tests)

;;; ヘルパー関数

(defun make-test-env (&key
                      (path "/api/test")
                      (method :get)
                      (remote-addr "192.168.1.100")
                      (session nil)
                      (headers nil))
  "テスト用の環境を作成"
  `(:path-info ,path
    :request-method ,method
    :remote-addr ,remote-addr
    :lack.session ,session
    :headers ,(or headers (make-hash-table :test 'equal))))

(defun make-test-app (&key (status 200) (body "OK"))
  "テスト用のアプリケーション関数を作成"
  (lambda (env)
    (list status
          '(("Content-Type" . "text/plain"))
          (list body))))

(defun extract-headers (response)
  "レスポンスからヘッダーを抽出"
  (second response))

(defun get-header (headers name)
  "ヘッダーから特定の値を取得"
  (cdr (assoc name headers :test #'string=)))

;;; エンドポイントマッチングのテスト

(test endpoint-matching
  "エンドポイントのパターンマッチングを確認"
  (let ((test-cases
         '(((:post "/api/auth/login") . (:limit 5 :window 60 :by :ip))
           ((:get "/api/posts") . (:limit 100 :window 60 :by :any))
           ((:post "/api/posts") . (:limit 10 :window 60 :by :user))
           ((:put "/api/posts/123") . (:limit 20 :window 60 :by :user))
           ((:get "/static/css/style.css") . nil))))
    (dolist (case test-cases)
      (destructuring-bind ((method path) . expected) case
        (let ((result (lisp-blog.middleware.rate-limit::match-endpoint method path)))
          (if expected
              (progn
                (is (= (getf expected :limit) (getf result :limit)))
                (is (= (getf expected :window) (getf result :window)))
                (is (eq (getf expected :by) (getf result :by))))
              (is-false result)))))))

;;; 識別子生成のテスト

(test identifier-generation-by-ip
  "IP基準の識別子生成を確認"
  (let ((env (make-test-env :remote-addr "10.0.0.1"))
        (config '(:by :ip)))
    (is (string= "ip:10.0.0.1"
                (lisp-blog.middleware.rate-limit::get-identifier env config)))))

(test identifier-generation-by-user
  "ユーザー基準の識別子生成を確認"
  (let ((env (make-test-env :session '(:user-id 42)))
        (config '(:by :user)))
    (is (string= "user:42"
                (lisp-blog.middleware.rate-limit::get-identifier env config))))

  ;; 未認証の場合はIPにフォールバック
  (let ((env (make-test-env :remote-addr "10.0.0.2"))
        (config '(:by :user)))
    (is (string= "ip:10.0.0.2"
                (lisp-blog.middleware.rate-limit::get-identifier env config)))))

(test identifier-generation-combined
  "複合識別子の生成を確認"
  (let ((env (make-test-env :remote-addr "10.0.0.3" :session '(:user-id 99)))
        (config '(:by :combined)))
    (is (string= "user:99:ip:10.0.0.3"
                (lisp-blog.middleware.rate-limit::get-identifier env config)))))

;;; IPアドレス取得のテスト

(test get-client-ip-direct
  "直接接続のIPアドレス取得を確認"
  (let ((env (make-test-env :remote-addr "192.168.1.1")))
    (is (string= "192.168.1.1"
                (lisp-blog.middleware.rate-limit::get-client-ip env)))))

(test get-client-ip-forwarded
  "X-Forwarded-For経由のIPアドレス取得を確認"
  (let ((headers (make-hash-table :test 'equal)))
    (setf (gethash "x-forwarded-for" headers) "203.0.113.1, 198.51.100.2")
    (let ((env (make-test-env :remote-addr "10.0.0.1" :headers headers)))
      (is (string= "203.0.113.1"
                  (lisp-blog.middleware.rate-limit::get-client-ip env))))))

;;; ホワイトリストのテスト

(test whitelist-localhost
  "ローカルホストのホワイトリストを確認"
  (is-true (lisp-blog.middleware.rate-limit::ip-whitelisted-p "127.0.0.1"))
  (is-true (lisp-blog.middleware.rate-limit::ip-whitelisted-p "::1"))
  (is-true (lisp-blog.middleware.rate-limit::ip-whitelisted-p "localhost")))

(test whitelist-external
  "外部IPがホワイトリストに含まれないことを確認"
  (is-false (lisp-blog.middleware.rate-limit::ip-whitelisted-p "8.8.8.8"))
  (is-false (lisp-blog.middleware.rate-limit::ip-whitelisted-p "192.168.1.100")))

;;; ミドルウェア動作のテスト（簡易版）

(test middleware-adds-headers
  "レート制限ヘッダーが追加されることを確認"
  (connect-rate-limiter)
  (unwind-protect
       (let* ((app (make-test-app))
              (middleware (rate-limit-middleware app))
              (env (make-test-env :path "/api/posts" :method :get)))
         ;; リセット
         (reset-rate-limit "ip:192.168.1.100")

         ;; リクエスト実行
         (let* ((response (funcall middleware env))
                (headers (extract-headers response)))
           (is (get-header headers "X-RateLimit-Limit"))
           (is (get-header headers "X-RateLimit-Remaining"))
           (is (get-header headers "X-RateLimit-Reset"))))
    (disconnect-rate-limiter)))

(test middleware-allows-whitelisted
  "ホワイトリストIPは制限を受けないことを確認"
  (connect-rate-limiter)
  (unwind-protect
       (let* ((app (make-test-app))
              (middleware (rate-limit-middleware app))
              (env (make-test-env :remote-addr "127.0.0.1")))
         ;; ローカルホストからのリクエスト
         (let ((response (funcall middleware env)))
           (is (= 200 (first response)))
           ;; レート制限ヘッダーがないことを確認
           (is-false (get-header (extract-headers response) "X-RateLimit-Limit"))))
    (disconnect-rate-limiter)))

(test middleware-returns-429
  "制限超過時に429を返すことを確認"
  (connect-rate-limiter)
  (unwind-protect
       (let* ((app (make-test-app))
              ;; カスタム制限（テスト用に1回のみ）
              (custom-limits '(((:get "/api/test") . (:limit 1 :window 10 :by :ip))))
              (middleware (make-rate-limit-middleware :custom-limits custom-limits))
              (wrapped (funcall middleware app))
              (env (make-test-env :path "/api/test" :method :get)))
         ;; リセット
         (reset-rate-limit "ip:192.168.1.100")

         ;; 1回目は成功
         (let ((response (funcall wrapped env)))
           (is (= 200 (first response))))

         ;; 2回目は429
         (let ((response (funcall wrapped env)))
           (is (= 429 (first response)))
           (is (get-header (extract-headers response) "Retry-After"))))
    (disconnect-rate-limiter)))

;;; レスポンスヘッダーのテスト

(test rate-limit-headers-format
  "レート制限ヘッダーの形式を確認"
  (let ((headers nil))
    (setf headers (lisp-blog.middleware.rate-limit::add-rate-limit-headers
                  headers 100 45 1699564800))
    (is (string= "100" (get-header headers "X-RateLimit-Limit")))
    (is (string= "45" (get-header headers "X-RateLimit-Remaining")))
    (is (string= "1699564800" (get-header headers "X-RateLimit-Reset")))))

;;; エラーレスポンスのテスト

(test error-response-format
  "429エラーレスポンスの形式を確認"
  (let ((condition (make-condition 'lisp-blog.util.rate-limiter:rate-limit-exceeded
                                  :limit 100
                                  :reset-time 1699564800
                                  :retry-after 30)))
    (let ((response (lisp-blog.middleware.rate-limit::make-error-response condition)))
      (is (= 429 (first response)))
      (is (string= "30" (get-header (second response) "Retry-After")))
      (is (search "Rate limit exceeded" (first (third response)))))))

;;; カスタム制限のテスト

(test custom-limits-override
  "カスタム制限が適用されることを確認"
  (connect-rate-limiter)
  (unwind-protect
       (let* ((app (make-test-app))
              (custom-limits '(((:get "/special") . (:limit 2 :window 5 :by :ip))))
              (middleware (make-rate-limit-middleware :custom-limits custom-limits))
              (wrapped (funcall middleware app))
              (env (make-test-env :path "/special" :method :get)))
         ;; リセット
         (reset-rate-limit "ip:192.168.1.100")

         ;; カスタム制限が適用される
         (let ((response (funcall wrapped env)))
           (is (= 200 (first response)))
           (is (string= "2" (get-header (extract-headers response) "X-RateLimit-Limit")))))
    (disconnect-rate-limiter)))

;;; クリーンアップ

(defun cleanup-test-rate-limits ()
  "テスト用のレート制限をクリーンアップ"
  (when lisp-blog.util.rate-limiter:*rate-limiter-connection*
    (reset-rate-limit "ip:192.168.1.100")
    (reset-rate-limit "ip:10.0.0.1")
    (reset-rate-limit "ip:10.0.0.2")
    (reset-rate-limit "ip:10.0.0.3")
    (reset-rate-limit "user:42")
    (reset-rate-limit "user:99")))

(def-fixture rate-limit-middleware-cleanup ()
  "各テスト後のクリーンアップ"
  (cleanup-test-rate-limits)
  (&body))

(in-suite rate-limit-middleware-tests)