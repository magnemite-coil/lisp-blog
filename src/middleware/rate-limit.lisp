(in-package :cl-user)
(defpackage lisp-blog.middleware.rate-limit
  (:use :cl)
  (:import-from :lisp-blog.middleware.session
                :*redis-connection*)
  (:import-from :lisp-blog.util.json
                :json-error-with-code)
  (:export :rate-limit-middleware
           :*endpoint-limits*
           :*whitelist*))
(in-package :lisp-blog.middleware.rate-limit)

;;; 設定

(defparameter *endpoint-limits*
  '(((:post "/api/auth/login")     . (:limit 5  :window 60))
    ((:post "/api/auth/register")  . (:limit 3  :window 300)))
  "エンドポイントごとのレート制限設定

   形式: ((method path) . (:limit N :window seconds))
   - method: HTTPメソッド（キーワード）
   - path: パス（文字列、完全一致）
   - limit: ウィンドウ内の最大リクエスト数
   - window: ウィンドウサイズ（秒）")

(defparameter *whitelist*
  '("127.0.0.1" "::1" "localhost")
  "レート制限を適用しないIPアドレス")

;;; ユーティリティ関数

(defun universal-to-unix (universal-time)
  "Common Lisp時間をUnix timestampに変換

   Common Lispは1900年1月1日基準、Unixは1970年1月1日基準
   差分: 2208988800秒"
  (- universal-time 2208988800))

(defun whitelist-enabled-p ()
  "ホワイトリストが有効かチェック

   環境変数 RATE_LIMIT_WHITELIST_DISABLED=true でテスト時に無効化可能"
  (let ((disabled (uiop:getenv "RATE_LIMIT_WHITELIST_DISABLED")))
    (not (and disabled
              (or (string-equal disabled "true")
                  (string-equal disabled "1"))))))

(defun ip-whitelisted-p (ip)
  "IPアドレスがホワイトリストに含まれるかチェック"
  (and (whitelist-enabled-p)
       (member ip *whitelist* :test #'string=)))

(defun get-client-ip (env)
  "クライアントIPアドレスを取得

   優先順位:
   1. X-Forwarded-For ヘッダー（プロキシ経由）
   2. X-Real-IP ヘッダー（nginx等）
   3. REMOTE_ADDR（直接接続）"
  (let ((headers (getf env :headers)))
    (or (gethash "x-forwarded-for" headers)
        (gethash "x-real-ip" headers)
        (getf env :remote-addr)
        "unknown")))

(defun match-endpoint (method path)
  "エンドポイントの設定を取得

   完全一致のみ（正規表現は使用しない）

   引数:
     method - HTTPメソッド（キーワード、例: :POST）
     path - リクエストパス（文字列）

   戻り値:
     設定plist (:limit N :window seconds) または NIL"
  (let ((key (list method path)))
    (cdr (assoc key *endpoint-limits* :test #'equal))))

;;; レート制限チェック

(defun check-rate-limit (identifier limit window)
  "レート制限をチェック

   Redisのシンプルなカウンター方式を使用:
   - INCR でカウンターをインクリメント
   - EXPIRE でTTLを設定

   引数:
     identifier - 識別子（文字列）
     limit - 最大リクエスト数
     window - ウィンドウサイズ（秒）

   戻り値:
     (values allowed-p remaining reset-time)
     - allowed-p: T（許可）または NIL（拒否）
     - remaining: 残りリクエスト数
     - reset-time: リセット時刻（Unix timestamp）"
  (unless *redis-connection*
    ;; Redis未接続の場合は許可（可用性優先）
    (return-from check-rate-limit
      (values t limit (universal-to-unix (+ (get-universal-time) window)))))

  (let* ((key (format nil "rate-limit:~A" identifier))
         (current-str (redis:red-get key))
         (count (if current-str
                    (parse-integer current-str :junk-allowed t)
                    0))
         (ttl (redis:red-ttl key))
         (reset-time (universal-to-unix
                      (+ (get-universal-time)
                         (if (and ttl (> ttl 0)) ttl window)))))
    (if (< count limit)
        ;; 許可: カウンターをインクリメント
        (let ((new-count (redis:red-incr key)))
          ;; 初回（カウンターが1）のみTTL設定
          (when (= new-count 1)
            (redis:red-expire key window))
          (values t (- limit new-count) reset-time))
        ;; 拒否: 制限超過
        (values nil 0 reset-time))))

;;; レスポンス生成

(defun add-rate-limit-headers (response limit remaining reset-time)
  "レスポンスにレート制限ヘッダーを追加

   既存のCORS/CSRFミドルウェアと同じパターンを使用
   Lackはキーワードシンボル形式のヘッダーを使用"
  (destructuring-bind (status headers body) response
    (list status
          (append headers
                  (list :x-ratelimit-limit (write-to-string limit)
                        :x-ratelimit-remaining (write-to-string remaining)
                        :x-ratelimit-reset (write-to-string reset-time)))
          body)))

(defun make-429-response (limit reset-time retry-after)
  "レート制限超過時の429レスポンスを生成

   csrf.lispの make-csrf-error-response と同じパターン"
  (multiple-value-bind (json status headers)
      (json-error-with-code
       "RATE_LIMIT_EXCEEDED"
       "Too many requests. Please try again later."
       :status 429)
    (list status
          (append headers
                  (list :x-ratelimit-limit (write-to-string limit)
                        :x-ratelimit-remaining "0"
                        :x-ratelimit-reset (write-to-string reset-time)
                        :retry-after (write-to-string retry-after)))
          (list json))))

;;; ミドルウェア

(defun rate-limit-middleware (app)
  "レート制限ミドルウェア

   シンプルなカウンター方式でレート制限を実装:
   - IPアドレス + メソッド + パスで識別
   - 設定されたエンドポイントのみ制限
   - 制限超過時は429エラーを返す"
  (lambda (env)
    (let* ((path (getf env :path-info))
           (method (getf env :request-method))
           (ip (get-client-ip env))
           (config (match-endpoint method path)))
      (cond
        ;; 制限設定がない場合はそのまま通過
        ((null config)
         (funcall app env))

        ;; ホワイトリストに含まれる場合はそのまま通過
        ((ip-whitelisted-p ip)
         (funcall app env))

        ;; レート制限をチェック
        (t
         (let* ((limit (getf config :limit))
                (window (getf config :window))
                (identifier (format nil "ip:~A:~(~A~):~A" ip method path)))
           (multiple-value-bind (allowed remaining reset-time)
               (check-rate-limit identifier limit window)
             (if allowed
                 ;; 許可: ヘッダー付きで次へ
                 (let ((response (funcall app env)))
                   (add-rate-limit-headers response limit remaining reset-time))
                 ;; 拒否: 429エラー
                 (make-429-response limit reset-time window)))))))))
