(in-package :lisp-blog-test)

;;; レート制限ミドルウェアのテストスイート

(deftest rate-limit-utility-tests
  (testing "universal-to-unix - Common Lisp時間をUnix timestampに変換"
    (let* ((cl-time (get-universal-time))
           (unix-time (lisp-blog.middleware.rate-limit::universal-to-unix cl-time)))
      ;; Unix時間は正の整数
      (ok (integerp unix-time))
      (ok (> unix-time 0))
      ;; 2020年以降の時間（1577836800秒以上）
      (ok (> unix-time 1577836800))))

  (testing "universal-to-unix - 既知の値で変換を確認"
    ;; Common Lisp時間 3600000000 = Unix時間 1391011200 (2014-01-29)
    (let ((unix-time (lisp-blog.middleware.rate-limit::universal-to-unix 3600000000)))
      (ok (= unix-time 1391011200))))

  (testing "match-endpoint - 完全一致で設定を取得"
    (let ((config (lisp-blog.middleware.rate-limit::match-endpoint :post "/api/auth/login")))
      (ok config)
      (ok (= 5 (getf config :limit)))
      (ok (= 60 (getf config :window)))))

  (testing "match-endpoint - 登録エンドポイントの設定を取得"
    (let ((config (lisp-blog.middleware.rate-limit::match-endpoint :post "/api/auth/register")))
      (ok config)
      (ok (= 3 (getf config :limit)))
      (ok (= 300 (getf config :window)))))

  (testing "match-endpoint - 未登録エンドポイントはNIL"
    (let ((config (lisp-blog.middleware.rate-limit::match-endpoint :get "/api/posts")))
      (ok (null config))))

  (testing "match-endpoint - メソッドが異なる場合はNIL"
    (let ((config (lisp-blog.middleware.rate-limit::match-endpoint :get "/api/auth/login")))
      (ok (null config))))

  (testing "match-endpoint - パスが部分一致でもNIL（完全一致のみ）"
    (let ((config (lisp-blog.middleware.rate-limit::match-endpoint :post "/api/auth/login/extra")))
      (ok (null config))))

  (testing "ip-whitelisted-p - デフォルトでlocalhostはホワイトリスト"
    ;; 環境変数を設定しない状態でテスト
    (sb-posix:unsetenv "RATE_LIMIT_WHITELIST_DISABLED")
    (ok (lisp-blog.middleware.rate-limit::ip-whitelisted-p "127.0.0.1"))
    (ok (lisp-blog.middleware.rate-limit::ip-whitelisted-p "::1"))
    (ok (lisp-blog.middleware.rate-limit::ip-whitelisted-p "localhost")))

  (testing "ip-whitelisted-p - 一般的なIPはホワイトリストに含まれない"
    (sb-posix:unsetenv "RATE_LIMIT_WHITELIST_DISABLED")
    (ok (not (lisp-blog.middleware.rate-limit::ip-whitelisted-p "192.168.1.1")))
    (ok (not (lisp-blog.middleware.rate-limit::ip-whitelisted-p "10.0.0.1"))))

  (testing "whitelist-enabled-p - デフォルトで有効"
    (sb-posix:unsetenv "RATE_LIMIT_WHITELIST_DISABLED")
    (ok (lisp-blog.middleware.rate-limit::whitelist-enabled-p)))

  (testing "whitelist-enabled-p - 環境変数で無効化可能"
    (unwind-protect
         (progn
           (sb-posix:setenv "RATE_LIMIT_WHITELIST_DISABLED" "true" 1)
           (ok (not (lisp-blog.middleware.rate-limit::whitelist-enabled-p))))
      (sb-posix:unsetenv "RATE_LIMIT_WHITELIST_DISABLED")))

  (testing "whitelist-enabled-p - 環境変数=1でも無効化可能"
    (unwind-protect
         (progn
           (sb-posix:setenv "RATE_LIMIT_WHITELIST_DISABLED" "1" 1)
           (ok (not (lisp-blog.middleware.rate-limit::whitelist-enabled-p))))
      (sb-posix:unsetenv "RATE_LIMIT_WHITELIST_DISABLED"))))

(deftest rate-limit-response-tests
  (testing "add-rate-limit-headers - ヘッダーを追加"
    (let* ((original '(200 (:content-type "application/json") ("body")))
           (result (lisp-blog.middleware.rate-limit::add-rate-limit-headers
                    original 10 8 1234567890)))
      ;; ステータスは変更なし
      (ok (= 200 (first result)))
      ;; ヘッダーにレート制限情報が追加
      (ok (string= "10" (getf (second result) :x-ratelimit-limit)))
      (ok (string= "8" (getf (second result) :x-ratelimit-remaining)))
      (ok (string= "1234567890" (getf (second result) :x-ratelimit-reset)))
      ;; 元のヘッダーも保持
      (ok (string= "application/json" (getf (second result) :content-type)))
      ;; ボディは変更なし
      (ok (equal '("body") (third result)))))

  (testing "make-429-response - 正しいステータスコード"
    (let ((response (lisp-blog.middleware.rate-limit::make-429-response 5 1234567890 60)))
      (ok (= 429 (first response)))))

  (testing "make-429-response - レート制限ヘッダーが含まれる"
    (let ((response (lisp-blog.middleware.rate-limit::make-429-response 5 1234567890 60)))
      (ok (string= "5" (getf (second response) :x-ratelimit-limit)))
      (ok (string= "0" (getf (second response) :x-ratelimit-remaining)))
      (ok (string= "1234567890" (getf (second response) :x-ratelimit-reset)))
      (ok (string= "60" (getf (second response) :retry-after)))))

  (testing "make-429-response - JSON形式のエラーボディ"
    (let* ((response (lisp-blog.middleware.rate-limit::make-429-response 5 1234567890 60))
           (body (first (third response)))
           (parsed (jonathan:parse body :as :alist)))
      ;; エラー形式を確認（alistとして解析）
      (ok (null (cdr (assoc "success" parsed :test #'string=))))
      (let ((error-obj (cdr (assoc "error" parsed :test #'string=))))
        (ok (string= "RATE_LIMIT_EXCEEDED" (cdr (assoc "code" error-obj :test #'string=))))
        (ok (string= "Too many requests. Please try again later."
                     (cdr (assoc "message" error-obj :test #'string=))))))))

(deftest rate-limit-check-tests
  (testing "check-rate-limit - Redis未接続時は許可"
    (let ((lisp-blog.middleware.session:*redis-connection* nil))
      (multiple-value-bind (allowed remaining reset-time)
          (lisp-blog.middleware.rate-limit::check-rate-limit "test:identifier" 5 60)
        (ok allowed)
        (ok (= 5 remaining))
        (ok (integerp reset-time)))))

  (testing "check-rate-limit - Redis接続時に制限内で許可（Redis接続が必要）"
    (when lisp-blog.middleware.session:*redis-connection*
      ;; テスト用の一意なキーを使用
      (let* ((test-key (format nil "test:~A" (get-universal-time)))
             (full-key (format nil "rate-limit:~A" test-key)))
        ;; クリーンアップ
        (redis:red-del full-key)
        (unwind-protect
             (multiple-value-bind (allowed remaining reset-time)
                 (lisp-blog.middleware.rate-limit::check-rate-limit test-key 5 60)
               (ok allowed)
               (ok (= 4 remaining))
               (ok (integerp reset-time)))
          ;; テスト後のクリーンアップ
          (redis:red-del full-key)))))

  (testing "check-rate-limit - 制限超過時は拒否（Redis接続が必要）"
    (when lisp-blog.middleware.session:*redis-connection*
      (let* ((test-key (format nil "test:exceed:~A" (get-universal-time)))
             (full-key (format nil "rate-limit:~A" test-key)))
        ;; クリーンアップ
        (redis:red-del full-key)
        (unwind-protect
             (progn
               ;; 制限まで使い切る
               (dotimes (i 5)
                 (lisp-blog.middleware.rate-limit::check-rate-limit test-key 5 60))
               ;; 6回目は拒否
               (multiple-value-bind (allowed remaining reset-time)
                   (lisp-blog.middleware.rate-limit::check-rate-limit test-key 5 60)
                 (ok (not allowed))
                 (ok (= 0 remaining))
                 (ok (integerp reset-time))))
          ;; テスト後のクリーンアップ
          (redis:red-del full-key))))))

(deftest rate-limit-middleware-tests
  (testing "rate-limit-middleware - 制限設定がないパスは通過"
    (let* ((app (lambda (env)
                  (declare (ignore env))
                  '(200 (:content-type "application/json") ("ok"))))
           (middleware (lisp-blog.middleware.rate-limit:rate-limit-middleware app))
           (env (list :path-info "/api/posts"
                      :request-method :get
                      :remote-addr "192.168.1.1"
                      :headers (make-hash-table :test #'equal))))
      (let ((response (funcall middleware env)))
        ;; レート制限ヘッダーは追加されない（設定がないため）
        (ok (= 200 (first response)))
        (ok (null (getf (second response) :x-ratelimit-limit))))))

  (testing "rate-limit-middleware - ホワイトリストIPは通過"
    (sb-posix:unsetenv "RATE_LIMIT_WHITELIST_DISABLED")
    (let* ((app (lambda (env)
                  (declare (ignore env))
                  '(200 (:content-type "application/json") ("ok"))))
           (middleware (lisp-blog.middleware.rate-limit:rate-limit-middleware app))
           (env (list :path-info "/api/auth/login"
                      :request-method :post
                      :remote-addr "127.0.0.1"
                      :headers (make-hash-table :test #'equal))))
      (let ((response (funcall middleware env)))
        ;; ホワイトリストなのでレート制限ヘッダーは追加されない
        (ok (= 200 (first response)))
        (ok (null (getf (second response) :x-ratelimit-limit)))))))
