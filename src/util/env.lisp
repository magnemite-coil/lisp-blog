(in-package :cl-user)
(defpackage lisp-blog.util.env
  (:use :cl)
  (:import-from :uiop
                :getenv)
  (:export :load-env
           :get-env
           :get-google-client-id
           :get-google-client-secret
           :get-google-redirect-uri
           :get-database-config
           :set-env
           :clear-env))
(in-package :lisp-blog.util.env)

;;; 環境変数読み込みユーティリティ
;;;
;;; このモジュールは.envファイルから環境変数を読み込み、
;;; OAuth認証に必要な設定値を提供します。

(defvar *env-file-path*
  (merge-pathnames ".env"
                   (asdf:system-source-directory :lisp-blog))
  ".envファイルのパス")

(defvar *env-vars* (make-hash-table :test 'equal)
  "環境変数を格納するハッシュテーブル")

(defun trim-string (str)
  "文字列の前後の空白を削除する"
  (string-trim '(#\Space #\Tab #\Newline #\Return) str))

(defun parse-env-line (line)
  "環境変数の行をパースして (key . value) のコンスセルを返す

   例: \"GOOGLE_CLIENT_ID=abc123\" → (\"GOOGLE_CLIENT_ID\" . \"abc123\")"
  (when (and (stringp line)
             (> (length line) 0)
             (not (char= (char line 0) #\#)))  ; コメント行をスキップ
    (let ((pos (position #\= line)))
      (when pos
        (let ((key (trim-string (subseq line 0 pos)))
              (value (trim-string (subseq line (1+ pos)))))
          (when (and (> (length key) 0)
                     (> (length value) 0))
            (cons key value)))))))

(defun load-env (&optional (file-path *env-file-path*))
  ".envファイルを読み込んで環境変数をハッシュテーブルに格納する

   使用例:
     (load-env)
     (get-env \"GOOGLE_CLIENT_ID\")"
  (when (probe-file file-path)
    (with-open-file (stream file-path :direction :input)
      (loop for line = (read-line stream nil nil)
            while line
            for parsed = (parse-env-line line)
            when parsed
            do (setf (gethash (car parsed) *env-vars*) (cdr parsed))))
    (format t "~&[ENV] .envファイルを読み込みました: ~A行~%"
            (hash-table-count *env-vars*))
    t))

(defun get-env (key &optional default)
  "環境変数を取得する（.envファイルまたはOSの環境変数から）

   優先順位:
   1. .envファイルの値
   2. OSの環境変数
   3. デフォルト値

   引数:
     key - 環境変数名（文字列）
     default - デフォルト値（オプション）

   戻り値:
     環境変数の値（文字列）またはNIL"
  (or (gethash key *env-vars*)
      (uiop:getenv key)
      default))

;;; Google OAuth 2.0設定の取得

(defun get-google-client-id ()
  "Google OAuthのクライアントIDを取得"
  (or (get-env "GOOGLE_CLIENT_ID")
      (error "GOOGLE_CLIENT_ID が設定されていません。.envファイルを確認してください。")))

(defun get-google-client-secret ()
  "Google OAuthのクライアントシークレットを取得"
  (or (get-env "GOOGLE_CLIENT_SECRET")
      (error "GOOGLE_CLIENT_SECRET が設定されていません。.envファイルを確認してください。")))

(defun get-google-redirect-uri ()
  "Google OAuthのリダイレクトURIを取得"
  (or (get-env "GOOGLE_REDIRECT_URI")
      "http://localhost:8080/api/auth/google/callback"))

;;; データベース設定の取得

(defun get-database-config (&key (test-mode nil))
  "データベース設定を環境変数から取得する

   引数:
     test-mode - テスト用データベースの設定を取得するかどうか

   戻り値:
     Mitoに渡すデータベース接続設定のプロパティリスト

   使用例:
     (get-database-config)  ; 本番用DB設定
     (get-database-config :test-mode t)  ; テスト用DB設定"
  (if test-mode
      ;; テスト用データベース設定
      (list :postgres
            :database-name (get-env "TEST_DB_NAME" "lisp_blog_test")
            :username (get-env "TEST_DB_USER" "bloguser")
            :password (get-env "TEST_DB_PASSWORD" "")
            :host (get-env "TEST_DB_HOST" "localhost")
            :port (parse-integer (get-env "TEST_DB_PORT" "5432")))
      ;; 本番用データベース設定
      (let ((password (get-env "DB_PASSWORD")))
        ;; パスワードが設定されていない場合は警告を出すが、続行する
        ;; （開発環境では空パスワードを許可）
        (when (or (null password) (string= password ""))
          (warn "DB_PASSWORD が設定されていません。本番環境では必ず設定してください。"))
        (list :postgres
              :database-name (get-env "DB_NAME" "blogdb")
              :username (get-env "DB_USER" "bloguser")
              :password (or password "")
              :host (get-env "DB_HOST" "localhost")
              :port (parse-integer (get-env "DB_PORT" "5432"))))))

;;; テスト用ヘルパー関数

(defun set-env (key value)
  "環境変数を設定する（テスト用）

   引数:
     key - 環境変数名（文字列）
     value - 設定する値（文字列）"
  (setf (gethash key *env-vars*) value))

(defun clear-env (key)
  "環境変数を削除する（テスト用）

   引数:
     key - 環境変数名（文字列）"
  (remhash key *env-vars*))
