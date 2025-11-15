(in-package :cl-user)
(defpackage lisp-blog.middleware.rate-limit
  (:use :cl)
  (:import-from :lisp-blog.util.rate-limiter
                :check-rate-limit
                :get-rate-limit-info
                :rate-limit-exceeded
                :rate-limit-exceeded-limit
                :rate-limit-exceeded-reset-time
                :rate-limit-exceeded-retry-after)
  (:import-from :lisp-blog.middleware.session
                :get-session-user-id)
  (:import-from :lack.request
                :request-path-info
                :request-method
                :request-headers
                :request-env)
  (:import-from :cl-ppcre
                :scan)
  (:export :*rate-limit-middleware*
           :make-rate-limit-middleware
           :*endpoint-limits*))
(in-package :lisp-blog.middleware.rate-limit)

;;; レート制限ミドルウェア
;;;
;;; 各エンドポイントに対してレート制限を適用します。
;;; 識別子はユーザーID、IPアドレス、またはその組み合わせを使用。

;;; エンドポイント別の制限設定

(defparameter *endpoint-limits*
  '(;; 認証関連（厳しく制限）
    ((:post "/api/auth/login")      . (:limit 5 :window 60 :by :ip))
    ((:post "/api/auth/register")   . (:limit 3 :window 300 :by :ip))
    ((:post "/api/auth/reset")      . (:limit 3 :window 3600 :by :ip))
    ((:post "/api/auth/logout")     . (:limit 10 :window 60 :by :user))

    ;; OAuth（中程度）
    ((:get "/api/auth/google")      . (:limit 10 :window 60 :by :ip))
    ((:get "/api/auth/google/callback") . (:limit 10 :window 60 :by :ip))

    ;; 読み取り操作（緩め）
    ((:get "/api/posts")            . (:limit 100 :window 60 :by :any))
    ((:get "/api/posts/\\d+")       . (:limit 200 :window 60 :by :any))
    ((:get "/api/users/\\d+")       . (:limit 100 :window 60 :by :any))

    ;; 書き込み操作（中程度）
    ((:post "/api/posts")           . (:limit 10 :window 60 :by :user))
    ((:put "/api/posts/\\d+")       . (:limit 20 :window 60 :by :user))
    ((:delete "/api/posts/\\d+")    . (:limit 10 :window 60 :by :user))

    ;; アバターアップロード（厳しく制限）
    ((:post "/api/user/avatar")     . (:limit 10 :window 3600 :by :user))  ; 10回/時間
    ((:delete "/api/user/avatar")   . (:limit 5 :window 3600 :by :user))   ; 5回/時間

    ;; プロフィール設定（中程度）
    ((:get "/api/user/profile")     . (:limit 30 :window 60 :by :any))     ; 30回/分
    ((:put "/api/user/profile")     . (:limit 5 :window 60 :by :user))     ; 5回/分

    ;; デフォルト（その他のAPIエンドポイント）
    ((:any "/api/.*")               . (:limit 1000 :window 300 :by :ip))

    ;; 静的ファイルは制限なし
    ((:get "/static/.*")            . nil)
    ((:get "/assets/.*")            . nil)
    ((:get "/favicon.ico")          . nil))
  "エンドポイントごとのレート制限設定

   形式: ((method path-pattern) . (:limit N :window S :by TYPE))
   - method: :get, :post, :put, :delete, :any
   - path-pattern: 正規表現パターン
   - limit: ウィンドウ内の最大リクエスト数
   - window: ウィンドウサイズ（秒）
   - by: :ip（IPアドレス）, :user（ユーザーID）, :any（どちらか）, :combined（両方）")

(defparameter *whitelist*
  '("127.0.0.1"
    "::1"
    "localhost")
  "レート制限を適用しないIPアドレスのリスト")

;;; ユーティリティ関数

(defun get-client-ip (env)
  "クライアントのIPアドレスを取得

   信頼できるプロキシからのX-Forwarded-Forヘッダーを考慮"
  (or ;; プロキシ経由の場合
      (let ((forwarded (gethash "x-forwarded-for" (getf env :headers))))
        (when forwarded
          (first (cl-ppcre:split "\\s*,\\s*" forwarded))))
      ;; 直接接続の場合
      (getf env :remote-addr)
      ;; デフォルト
      "unknown"))

(defun normalize-ip (ip)
  "IPアドレスを正規化

   IPv6ローカルホスト表記を IPv4 127.0.0.1 に統一
   nilまたは空文字列の場合は 'unknown' を返す

   引数:
     ip - IPアドレス文字列（またはnil）

   戻り値:
     正規化されたIPアドレス文字列"
  (cond
    ;; nil または空文字列
    ((or (null ip) (string= ip ""))
     "unknown")

    ;; IPv6 localhost の各種表記
    ((or (string= ip "::1")
         (string= ip "::ffff:127.0.0.1")
         (string= ip "0:0:0:0:0:0:0:1"))
     "127.0.0.1")

    ;; localhost
    ((string= ip "localhost")
     "127.0.0.1")

    ;; その他のIPアドレスはそのまま
    (t ip)))

(defun ip-whitelisted-p (ip)
  "IPアドレスがホワイトリストに含まれるかチェック"
  (member (normalize-ip ip) *whitelist* :test #'string=))

(defun match-endpoint (method path)
  "リクエストに対応するレート制限設定を検索

   戻り値:
     マッチした設定のplist、またはnil"
  (loop for ((limit-method pattern) . config) in *endpoint-limits*
        when (and (or (eq limit-method :any)
                     (eq limit-method method))
                 (cl-ppcre:scan pattern path))
          return config))

(defun get-identifier (env config)
  "レート制限の識別子を生成

   config の :by パラメータに応じて:
   - :ip - IPアドレス
   - :user - ユーザーID（未認証の場合はIPを使用）
   - :any - ユーザーIDがあればそれを、なければIP
   - :combined - user:ip の組み合わせ"
  (let* ((ip (get-client-ip env))
         (session (getf env :lack.session))
         (user-id (cond
                    ;; セッションID文字列の場合（本番）
                    ((stringp session)
                     (get-session-user-id session))
                    ;; plistの場合（テスト用）
                    ((and (listp session) session)
                     (getf session :user-id))
                    ;; その他（nil等）
                    (t nil))))
    (case (getf config :by :ip)
      (:ip
       (format nil "ip:~A" ip))
      (:user
       (if user-id
           (format nil "user:~A" user-id)
           (format nil "ip:~A" ip)))
      (:any
       (if user-id
           (format nil "user:~A" user-id)
           (format nil "ip:~A" ip)))
      (:combined
       (if user-id
           (format nil "user:~A:ip:~A" user-id ip)
           (format nil "ip:~A" ip)))
      (otherwise
       (format nil "ip:~A" ip)))))

(defun add-rate-limit-headers (headers limit remaining reset-time)
  "レート制限情報をレスポンスヘッダーに追加

   X-RateLimit-Limit: 制限値
   X-RateLimit-Remaining: 残りリクエスト数
   X-RateLimit-Reset: リセット時刻（Unix timestamp）"
  (append headers
          `(("X-RateLimit-Limit" . ,(format nil "~A" limit))
            ("X-RateLimit-Remaining" . ,(format nil "~A" remaining))
            ("X-RateLimit-Reset" . ,(format nil "~A" reset-time)))))

(defun make-error-response (condition)
  "レート制限エラーのレスポンスを生成"
  (let* ((limit (rate-limit-exceeded-limit condition))
         (reset-time (rate-limit-exceeded-reset-time condition))
         (retry-after (rate-limit-exceeded-retry-after condition))
         (headers `(("Content-Type" . "application/json")
                   ("Retry-After" . ,(format nil "~A" retry-after))))
         (headers-with-limit (add-rate-limit-headers headers limit 0 reset-time))
         (body (format nil "{\"error\":\"Too Many Requests\",\"message\":\"Rate limit exceeded\",\"retry_after\":~A}"
                      retry-after)))
    (list 429 headers-with-limit (list body))))

;;; ミドルウェア定義

(defun rate-limit-middleware (app)
  "レート制限を適用するミドルウェア

   使用方法:
     (lack:builder
      (:rate-limit)
      app)"
  (lambda (env)
    (block rate-limit-block
      (let* ((path (getf env :path-info))
             (method (getf env :request-method))
             (ip (get-client-ip env)))

        ;; ホワイトリストチェック
        (when (ip-whitelisted-p ip)
          (return-from rate-limit-block (funcall app env)))

        ;; エンドポイント設定を検索
        (let ((config (match-endpoint method path)))
          ;; 制限なしの場合はそのまま通す
          (when (null config)
            (return-from rate-limit-block (funcall app env)))

        ;; レート制限チェック
        (let* ((identifier (get-identifier env config))
               (limit (getf config :limit 100))
               (window (getf config :window 60)))
          (handler-case
              ;; レート制限をチェック
              (multiple-value-bind (allowed remaining reset-time)
                  (check-rate-limit identifier
                                   :limit limit
                                   :window window
                                   :cost 1)
                ;; allowedフラグをチェック
                (if allowed
                    ;; 許可された場合、アプリケーションを実行
                    (let ((response (funcall app env)))
                      ;; レスポンスにヘッダーを追加
                      (destructuring-bind (status headers body) response
                        (list status
                              (add-rate-limit-headers headers limit remaining reset-time)
                              body)))
                    ;; 拒否された場合、429エラーを返す
                    (let* ((headers `(("Content-Type" . "application/json")))
                           (headers-with-limit (add-rate-limit-headers headers limit 0 reset-time))
                           (body (format nil "{\"error\":\"Too Many Requests\",\"message\":\"Rate limit exceeded\"}")))
                      (list 429 headers-with-limit (list body)))))
            ;; レート制限超過
            (rate-limit-exceeded (e)
              (make-error-response e)))))))))

(defparameter *rate-limit-middleware*
  #'rate-limit-middleware
  "レート制限ミドルウェアのインスタンス")

(defun make-rate-limit-middleware (&key custom-limits)
  "カスタム設定でレート制限ミドルウェアを作成

   引数:
     custom-limits - カスタムのエンドポイント制限設定

   使用例:
     (make-rate-limit-middleware
      :custom-limits '(((:post \"/api/special\") . (:limit 1 :window 60 :by :ip))))"
  (let ((*endpoint-limits* (or custom-limits *endpoint-limits*)))
    #'rate-limit-middleware))

;;; デバッグ用関数

(defun test-endpoint-matching ()
  "エンドポイントマッチングのテスト"
  (let ((test-cases '((:post "/api/auth/login")
                     (:get "/api/posts")
                     (:post "/api/posts")
                     (:put "/api/posts/123")
                     (:get "/api/posts/456")
                     (:get "/static/css/style.css")
                     (:get "/api/unknown"))))
    (dolist (case test-cases)
      (destructuring-bind (method path) case
        (let ((config (match-endpoint method path)))
          (format t "~&~A ~A -> ~A~%"
                  method path
                  (if config
                      (format nil "limit=~A, window=~A, by=~A"
                              (getf config :limit)
                              (getf config :window)
                              (getf config :by))
                      "No limit")))))))