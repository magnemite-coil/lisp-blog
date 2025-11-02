(in-package :cl-user)
(defpackage lisp-blog.util.http-client
  (:use :cl)
  (:import-from :lisp-blog.util.conditions
                :validation-error
                :authentication-error
                :system-error)
  (:import-from :dexador)
  (:export :safe-request
           :safe-get
           :safe-post
           :*default-timeout*
           :*default-retry-codes*
           :http-error
           :http-error-status
           :http-error-body
           :http-error-url
           :http-error-method))
(in-package :lisp-blog.util.http-client)

;;; 外部API通信用の安全なHTTPクライアント
;;;
;;; このモジュールは、外部APIとの通信において統一的なエラーハンドリングを提供します。
;;; - HTTPステータスコードに応じた適切なエラー処理
;;; - ネットワークエラーとタイムアウトの処理
;;; - リトライ機能（レート制限やサーバーエラー時）
;;; - ログ出力（将来的にloggerモジュールに移行予定）

;;; 設定パラメータ

(defparameter *default-timeout* 30
  "デフォルトのタイムアウト秒数")

(defparameter *default-retry-codes* '(408 429 502 503 504)
  "リトライ可能なHTTPステータスコードのリスト")

;;; エラー条件の定義

(define-condition http-error (error)
  ((status :initarg :status
           :reader http-error-status
           :documentation "HTTPステータスコード")
   (body :initarg :body
         :reader http-error-body
         :documentation "エラーレスポンスボディ")
   (url :initarg :url
        :reader http-error-url
        :documentation "リクエストURL")
   (method :initarg :method
           :reader http-error-method
           :documentation "HTTPメソッド"))
  (:documentation "HTTP通信エラーを表す条件")
  (:report (lambda (condition stream)
             (format stream "HTTP ~A error on ~A ~A: ~A"
                     (http-error-status condition)
                     (http-error-method condition)
                     (http-error-url condition)
                     (http-error-body condition)))))

;;; 内部ヘルパー関数

(defun log-warn (format-string &rest args)
  "警告ログを出力する（暫定実装）"
  (format *error-output* "~&[WARN] ~A~%"
          (apply #'format nil format-string args)))

(defun log-error (format-string &rest args)
  "エラーログを出力する（暫定実装）"
  (format *error-output* "~&[ERROR] ~A~%"
          (apply #'format nil format-string args)))

(defun log-debug (format-string &rest args)
  "デバッグログを出力する（暫定実装）"
  (when (equal (uiop:getenv "DEBUG") "true")
    (format *error-output* "~&[DEBUG] ~A~%"
            (apply #'format nil format-string args))))

(defun should-retry-p (status max-retries)
  "リトライすべきかどうかを判定する"
  (and (> max-retries 0)
       (member status *default-retry-codes*)))

;;; エラーハンドリング関数

(defun handle-http-error (dex-error url method)
  "HTTPエラーを処理して適切なConditionをシグナルする"
  (let ((status (dex:response-status dex-error))
        (body (dex:response-body dex-error)))
    ;; ログ出力（トークンなどの機密情報は出力しない）
    (log-warn "HTTP ~A error on ~A ~A"
              status method url)

    ;; ステータスコードに応じた適切なConditionをシグナル
    (case status
      (400  ; Bad Request
       (error 'validation-error
              :message (format nil "Invalid request: ~A"
                             (if (< (length body) 200)
                                 body
                                 (subseq body 0 200)))))

      (401  ; Unauthorized
       (error 'authentication-error
              :message "Authentication failed. Please check your credentials."))

      (403  ; Forbidden
       (error 'authentication-error
              :message "Access denied. Insufficient permissions."))

      (404  ; Not Found
       (error 'validation-error
              :message (format nil "Resource not found: ~A" url)))

      (408  ; Request Timeout
       (error 'system-error
              :message "Request timed out. The external service may be slow or unavailable."))

      (429  ; Too Many Requests
       (error 'system-error
              :message "Rate limit exceeded. Please try again later."))

      ((500 502 503)  ; Server errors (excluding 504 which is gateway timeout)
       (error 'system-error
              :message "External service is temporarily unavailable. Please try again later."))

      (504  ; Gateway Timeout
       (error 'system-error
              :message "Gateway timeout. The external service may be slow or unavailable."))

      (otherwise
       (error 'http-error
              :status status
              :body body
              :url url
              :method method)))))

(defun handle-network-error (err url)
  "ネットワークエラーを処理する"
  (log-error "Network error on ~A: ~A" url err)
  (error 'system-error
         :message "Network connection failed. Please check your internet connection."))

(defun handle-unexpected-error (err url)
  "予期しないエラーを処理する"
  (log-error "Unexpected error on ~A: ~A" url err)
  (error 'system-error
         :message "An unexpected error occurred while communicating with external service."))

;;; メイン関数

(defun safe-request (url &key
                         (method :get)
                         headers
                         content
                         (timeout *default-timeout*)
                         (max-retries 0)
                         (retry-delay 1))
  "安全なHTTPリクエストを実行する

   引数:
     url - リクエストURL（文字列）
     method - HTTPメソッド（:get :post :put :delete）
     headers - HTTPヘッダーのalist
     content - リクエストボディ（POSTやPUTの場合）
     timeout - タイムアウト秒数
     max-retries - 最大リトライ回数（デフォルト: 0）
     retry-delay - リトライ間隔（秒）

   戻り値:
     成功時: レスポンス文字列
     エラー時: 適切なConditionをシグナル

   使用例:
     (safe-get \"https://api.example.com/data\")
     (safe-post \"https://api.example.com/token\"
                :content '((\"grant_type\" . \"authorization_code\"))
                :headers '((\"Content-Type\" . \"application/x-www-form-urlencoded\")))

   エラー処理:
     - validation-error: 400, 404エラー
     - authentication-error: 401, 403エラー
     - system-error: ネットワークエラー、タイムアウト、サーバーエラー"
  (let ((attempt 0))
    (loop
      (incf attempt)
      (log-debug "HTTP ~A request to ~A (attempt ~A/~A)"
                 method url attempt (1+ max-retries))

      (handler-case
          ;; リクエストを実行
          (return
            (dexador:request url
                           :method method
                           :headers headers
                           :content content
                           :timeout timeout
                           :force-string t))

        ;; HTTPエラー（4xx, 5xx）
        (dex:http-request-failed (e)
          (let ((status (dex:response-status e)))
            ;; リトライ可能なエラーかチェック
            (if (and (should-retry-p status (- max-retries (1- attempt)))
                     (< attempt (1+ max-retries)))
                (progn
                  (log-debug "Retrying after ~A seconds due to status ~A..."
                            retry-delay status)
                  (sleep retry-delay)
                  ;; 指数バックオフ
                  (setf retry-delay (min (* retry-delay 2) 60)))
                ;; リトライ不可またはリトライ回数超過
                (handle-http-error e url method))))

        ;; ネットワークエラー
        (usocket:socket-error (e)
          (handle-network-error e url))

        ;; その他の予期しないエラー
        (error (e)
          (handle-unexpected-error e url))))))

(defun safe-get (url &rest args)
  "安全なGETリクエストを実行する

   引数:
     url - リクエストURL
     args - safe-requestに渡す追加の引数

   使用例:
     (safe-get \"https://api.example.com/data\"
               :timeout 10
               :max-retries 2)"
  (apply #'safe-request url :method :get args))

(defun safe-post (url &rest args)
  "安全なPOSTリクエストを実行する

   引数:
     url - リクエストURL
     args - safe-requestに渡す追加の引数

   使用例:
     (safe-post \"https://api.example.com/token\"
                :content '((\"code\" . \"abc123\"))
                :headers '((\"Content-Type\" . \"application/x-www-form-urlencoded\")))"
  (apply #'safe-request url :method :post args))