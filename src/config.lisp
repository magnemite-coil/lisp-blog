(in-package :cl-user)
(defpackage lisp-blog.config
  (:use :cl)
  (:export :*database*
           :*test-database*
           :load-database-config))
(in-package :lisp-blog.config)

(defvar *database* nil
  "データベース接続設定（環境変数から読み込む）")

(defvar *test-database* nil
  "テスト用データベース接続設定（環境変数から読み込む）")

(defun load-database-config ()
  "環境変数からデータベース設定を読み込む

   使用例:
     (load-database-config)
     *database*  ; => (:postgres :database-name \"blogdb\" ...)

   注意:
     この関数は通常、アプリケーション起動時に一度だけ呼び出されます。"
  ;; .envファイルを読み込む
  (lisp-blog.util.env:load-env)

  ;; データベース設定を取得
  (setf *database* (lisp-blog.util.env:get-database-config :test-mode nil))
  (setf *test-database* (lisp-blog.util.env:get-database-config :test-mode t))

  ;; 設定内容をログ出力（パスワード以外）
  (format t "~&[CONFIG] データベース設定を読み込みました:~%")
  (format t "  本番用DB: ~A@~A:~A/~A~%"
          (getf (cdr *database*) :username)
          (getf (cdr *database*) :host)
          (getf (cdr *database*) :port)
          (getf (cdr *database*) :database-name))
  (format t "  テスト用DB: ~A@~A:~A/~A~%"
          (getf (cdr *test-database*) :username)
          (getf (cdr *test-database*) :host)
          (getf (cdr *test-database*) :port)
          (getf (cdr *test-database*) :database-name))
  t)
