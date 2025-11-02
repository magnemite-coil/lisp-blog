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
