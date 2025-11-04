(in-package :cl-user)
(defpackage lisp-blog.util.rate-limiter
  (:use :cl)
  (:import-from :redis
                :connect
                :disconnect
                :with-connection
                :red-eval
                :red-hmget
                :red-hmset
                :red-expire
                :red-del
                :red-keys
                :red-ttl
                :red-hgetall)
  (:import-from :local-time
                :timestamp-to-unix
                :now)
  (:export :check-rate-limit
           :get-rate-limit-info
           :reset-rate-limit
           :consume-tokens
           :*rate-limiter-connection*
           :connect-rate-limiter
           :disconnect-rate-limiter
           :rate-limit-exceeded
           :rate-limit-exceeded-limit
           :rate-limit-exceeded-reset-time
           :rate-limit-exceeded-retry-after))
(in-package :lisp-blog.util.rate-limiter)

;;; レート制限実装（トークンバケットアルゴリズム）
;;;
;;; Redisを使用してトークンバケットアルゴリズムを実装します。
;;; 各識別子（ユーザーID、IPアドレスなど）に対してトークンバケットを管理し、
;;; リクエストごとにトークンを消費します。

;;; グローバル設定

(defparameter *rate-limiter-connection* nil
  "レート制限用のRedis接続（グローバルRedis接続を使用）")

(defparameter *rate-limiter-db* 2
  "Rate Limiter用のRedis DB番号（デフォルト: 2）")

(defparameter *token-refill-rate* 1
  "トークンの補充レート（トークン/秒）")

(defparameter *lua-consume-tokens* "
local key = KEYS[1]
local limit = tonumber(ARGV[1])
local window = tonumber(ARGV[2])
local cost = tonumber(ARGV[3])
local now = tonumber(ARGV[4])
local refill_rate = tonumber(ARGV[5])

-- バケット情報を取得
local bucket = redis.call('HMGET', key, 'tokens', 'last_refill')
local tokens = tonumber(bucket[1]) or limit
local last_refill = tonumber(bucket[2]) or now

-- 経過時間からトークンを補充
local elapsed = math.max(0, now - last_refill)
local tokens_to_add = elapsed * refill_rate
tokens = math.min(limit, tokens + tokens_to_add)

-- トークンを消費
local allowed = 0
local remaining = tokens
if tokens >= cost then
    tokens = tokens - cost
    allowed = 1
    remaining = tokens
end

-- バケット情報を更新
redis.call('HMSET', key, 'tokens', tokens, 'last_refill', now)
redis.call('EXPIRE', key, window * 2)

-- 次回リセット時刻を計算
local reset_time = now + window

return {allowed, remaining, reset_time}
"
  "トークン消費用のLuaスクリプト")

;;; エラー条件

(define-condition rate-limit-exceeded (error)
  ((limit :initarg :limit
          :reader rate-limit-exceeded-limit
          :documentation "制限値")
   (reset-time :initarg :reset-time
               :reader rate-limit-exceeded-reset-time
               :documentation "リセット時刻（Unix timestamp）")
   (retry-after :initarg :retry-after
                :reader rate-limit-exceeded-retry-after
                :documentation "再試行までの秒数"))
  (:documentation "レート制限超過エラー")
  (:report (lambda (condition stream)
             (format stream "Rate limit exceeded. Limit: ~A, Reset at: ~A, Retry after: ~A seconds"
                     (rate-limit-exceeded-limit condition)
                     (rate-limit-exceeded-reset-time condition)
                     (rate-limit-exceeded-retry-after condition)))))

;;; Redis接続管理

(defun connect-rate-limiter (&key (host "127.0.0.1") (port 6379) (db *rate-limiter-db*))
  "レート制限用のRedis接続を確立（グローバル接続を使用）"
  ;; グローバル接続が既に存在する場合はそれを使用
  (if redis::*connection*
      (progn
        (setf *rate-limiter-connection* redis::*connection*)
        ;; 指定されたDBに切り替え
        (redis:red-select db)
        (format t "~&Rate limiter using existing Redis connection (DB ~A)~%" db))
      ;; グローバル接続がない場合は新規作成
      (progn
        (setf *rate-limiter-connection*
              (redis:connect :host host :port port))
        (redis:red-select db)
        (format t "~&Rate limiter created new Redis connection (DB ~A)~%" db))))

(defun disconnect-rate-limiter ()
  "レート制限用のRedis接続を切断（グローバル接続は切断しない）"
  ;; グローバル接続と同じ場合は切断しない
  (when (and *rate-limiter-connection*
             (not (eq *rate-limiter-connection* redis::*connection*)))
    (handler-case
        (redis:red-quit *rate-limiter-connection*)
      (error (e)
        (format t "Warning: Failed to disconnect rate limiter Redis: ~A~%" e))))
  (setf *rate-limiter-connection* nil))

(defun ensure-connection ()
  "Redis接続を確認し、必要なら再接続"
  (unless *rate-limiter-connection*
    (connect-rate-limiter)))

;;; キー生成

(defun make-rate-limit-key (identifier window)
  "レート制限用のRedisキーを生成

   引数:
     identifier - 識別子（例: 'user:123', 'ip:192.168.1.1'）
     window - ウィンドウサイズ（秒）

   戻り値:
     Redisキー（例: 'rate:user:123:60'）"
  (format nil "rate:~A:~A" identifier window))

;;; コア機能

(defun consume-tokens (identifier &key
                                  (limit 100)
                                  (window 60)
                                  (cost 1)
                                  (refill-rate *token-refill-rate*))
  "トークンを消費してレート制限をチェック

   引数:
     identifier - レート制限の識別子
     limit - ウィンドウ内の最大トークン数
     window - ウィンドウサイズ（秒）
     cost - 消費するトークン数
     refill-rate - トークンの補充レート（トークン/秒）

   戻り値:
     (values allowed-p remaining reset-time)
     allowed-p - リクエストが許可されるか（t/nil）
     remaining - 残りトークン数
     reset-time - 次回リセット時刻（Unix timestamp）"
  (ensure-connection)
  (let* ((key (make-rate-limit-key identifier window))
         (now (timestamp-to-unix (now)))
         (result (redis:red-eval *lua-consume-tokens*
                                1  ; number of keys
                                key
                                limit
                                window
                                cost
                                now
                                refill-rate)))
    (destructuring-bind (allowed remaining reset-time) result
      (values (= allowed 1)
              (floor remaining)
              (floor reset-time)))))

(defun check-rate-limit (identifier &key
                                    (limit 100)
                                    (window 60)
                                    (cost 1))
  "レート制限をチェックし、超過時はエラーを発生

   引数:
     identifier - レート制限の識別子
     limit - ウィンドウ内の最大トークン数
     window - ウィンドウサイズ（秒）
     cost - 消費するトークン数

   戻り値:
     成功時: (values t remaining reset-time)
     失敗時: rate-limit-exceededエラーを発生"
  (multiple-value-bind (allowed-p remaining reset-time)
      (consume-tokens identifier
                     :limit limit
                     :window window
                     :cost cost)
    (if allowed-p
        (values t remaining reset-time)
        (let* ((now (timestamp-to-unix (now)))
               (retry-after (max 1 (- reset-time now))))
          (error 'rate-limit-exceeded
                 :limit limit
                 :reset-time reset-time
                 :retry-after retry-after)))))

(defun get-rate-limit-info (identifier &key
                                       (limit 100)
                                       (window 60))
  "現在のレート制限情報を取得（トークンは消費しない）

   引数:
     identifier - レート制限の識別子
     limit - ウィンドウ内の最大トークン数
     window - ウィンドウサイズ（秒）

   戻り値:
     (values remaining limit reset-time)
     remaining - 残りトークン数
     limit - 制限値
     reset-time - 次回リセット時刻"
  (ensure-connection)
  (let* ((key (make-rate-limit-key identifier window))
         (now (timestamp-to-unix (now)))
         (bucket (redis:red-hmget key "tokens" "last_refill"))
         (tokens (or (and (first bucket)
                         (parse-integer (first bucket) :junk-allowed t))
                    limit))
         (last-refill (or (and (second bucket)
                              (parse-integer (second bucket) :junk-allowed t))
                         now)))
    ;; 経過時間からトークンを補充（表示用）
    (let* ((elapsed (max 0 (- now last-refill)))
           (tokens-to-add (* elapsed *token-refill-rate*))
           (current-tokens (min limit (+ tokens tokens-to-add)))
           (reset-time (+ now window)))
      (values (floor current-tokens)
              limit
              reset-time))))

(defun reset-rate-limit (identifier &key (window 60))
  "特定の識別子のレート制限をリセット

   引数:
     identifier - レート制限の識別子
     window - ウィンドウサイズ（秒）

   戻り値:
     t（成功時）"
  (ensure-connection)
  (let ((key (make-rate-limit-key identifier window)))
    (redis:red-del key))
  t)

;;; ユーティリティ関数

(defun clear-expired-buckets (&key (pattern "rate:*"))
  "期限切れのバケットをクリーンアップ（メンテナンス用）

   注: RedisのEXPIREで自動削除されるため、通常は不要"
  (ensure-connection)
  (let ((keys (redis:red-keys pattern)))
    (dolist (key keys)
      (unless (redis:red-ttl key)
        (redis:red-del key)))))

(defun get-bucket-stats ()
  "現在のバケット統計を取得（デバッグ用）"
  (ensure-connection)
  (let ((keys (redis:red-keys "rate:*")))
    (format t "~&Active rate limit buckets: ~A~%" (length keys))
    (dolist (key (subseq keys 0 (min 10 (length keys))))
      (let ((ttl (redis:red-ttl key))
            (data (redis:red-hgetall key)))
        (format t "  ~A: TTL=~A, Data=~A~%" key ttl data)))))

;;; テスト用ヘルパー

(defun test-rate-limiter ()
  "レート制限の基本動作をテスト"
  (connect-rate-limiter)
  (unwind-protect
       (progn
         ;; テスト1: 正常なトークン消費
         (reset-rate-limit "test:user:1")
         (multiple-value-bind (allowed remaining reset)
             (consume-tokens "test:user:1" :limit 5 :window 10 :cost 1)
           (format t "~&Test 1 - First request: allowed=~A, remaining=~A~%"
                   allowed remaining))

         ;; テスト2: 複数回消費
         (dotimes (i 3)
           (multiple-value-bind (allowed remaining reset)
               (consume-tokens "test:user:1" :limit 5 :window 10 :cost 1)
             (format t "~&Test 2 - Request ~A: allowed=~A, remaining=~A~%"
                     (+ i 2) allowed remaining)))

         ;; テスト3: 制限超過
         (multiple-value-bind (allowed remaining reset)
             (consume-tokens "test:user:1" :limit 5 :window 10 :cost 2)
           (format t "~&Test 3 - Over limit: allowed=~A, remaining=~A~%"
                   allowed remaining))

         ;; テスト4: check-rate-limit でエラー発生
         (handler-case
             (check-rate-limit "test:user:2" :limit 1 :window 10 :cost 2)
           (rate-limit-exceeded (e)
             (format t "~&Test 4 - Exception caught: ~A~%" e)))

         (format t "~&All tests completed!~%"))
    (disconnect-rate-limiter)))