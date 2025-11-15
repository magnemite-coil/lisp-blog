(in-package :cl-user)
(defpackage lisp-blog
  (:use :cl)
  (:import-from :lisp-blog.config
                :*database*
                :load-database-config)
  (:import-from :lisp-blog.db
                :connect-db
                :disconnect-db)
  (:import-from :lisp-blog.middleware.session
                :connect-redis
                :disconnect-redis)
  (:import-from :lisp-blog.middleware.cors
                :cors-middleware)
  (:import-from :lisp-blog.middleware.csrf
                :csrf-protection-middleware)
  (:import-from :lisp-blog.middleware.request-size-limit
                :request-size-limit-middleware)
  (:import-from :lisp-blog.middleware.rate-limit
                :rate-limit-middleware)
  (:import-from :lisp-blog.util.rate-limiter
                :connect-rate-limiter
                :disconnect-rate-limiter)
  (:import-from :lisp-blog.web
                :*app*)
  (:export :start
           :stop))
(in-package :lisp-blog)

(defvar *server* nil
  "Clackサーバーインスタンス")

(defun start (&key (port 8080))
  "サーバーを起動"
  (format t "~%Starting lisp-blog server on port ~A...~%" port)

  ;; データベース設定を読み込み（環境変数から）
  (format t "Loading database configuration...~%")
  (load-database-config)

  ;; データベース接続
  (format t "Connecting to PostgreSQL...~%")
  (connect-db)

  ;; Redis接続
  (format t "Connecting to Redis...~%")
  (connect-redis)

  ;; レート制限用のRedis接続（セッション用とは別）
  (format t "Connecting rate limiter to Redis...~%")
  (connect-rate-limiter)

  ;; サーバー起動（ミドルウェアチェーンを適用）
  (format t "Starting Woo server...~%")
  (setf *server* (clack:clackup
                  (lack:builder
                   :session
                   #'csrf-protection-middleware
                   #'request-size-limit-middleware
                   #'rate-limit-middleware
                   #'cors-middleware
                   *app*)
                  :port port
                  :server :woo))

  (format t "~%✅ Server started successfully!~%")
  (format t "   API endpoint: http://localhost:~A/~%~%" port)

  *server*)

(defun stop ()
  "サーバーを停止"
  (format t "~%Stopping server...~%")

  ;; レート制限用Redis切断
  (format t "Disconnecting rate limiter from Redis...~%")
  (disconnect-rate-limiter)

  ;; Redis切断
  (format t "Disconnecting from Redis...~%")
  (disconnect-redis)

  ;; データベース切断
  (format t "Disconnecting from PostgreSQL...~%")
  (disconnect-db)

  ;; サーバー停止
  (when *server*
    (clack:stop *server*)
    (setf *server* nil))

  (format t "~%✅ Server stopped successfully!~%~%"))
