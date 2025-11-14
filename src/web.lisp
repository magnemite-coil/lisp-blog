(in-package :cl-user)
(defpackage lisp-blog.web
  (:use :cl :caveman2)
  (:import-from :lisp-blog.handler.auth
                :register-handler
                :login-handler
                :logout-handler
                :me-handler)
  (:import-from :lisp-blog.handler.post
                :create-post-handler
                :list-posts-handler
                :get-post-handler
                :update-post-handler
                :delete-post-handler
                :publish-post-handler
                :unpublish-post-handler)
  (:import-from :lisp-blog.handler.oauth
                :google-auth-start
                :google-auth-callback)
  (:import-from :lisp-blog.handler.profile
                :get-profile-handler
                :update-profile-handler)
  (:import-from :lisp-blog.handler.avatar
                :upload-avatar-handler
                :delete-avatar-handler)
  (:import-from :lisp-blog.util.aws-profile
                :load-aws-credentials-from-profile)
  (:export :*app*))
(in-package :lisp-blog.web)

;;
;; 静的ファイル配信設定
;;

(defparameter *static-directory*
  (asdf:system-relative-pathname :lisp-blog "static/")
  "静的ファイルのルートディレクトリ")

;;
;; AWS認証情報の初期化
;;

(defun initialize-aws-credentials ()
  "AWS認証情報をプロファイルから読み込む

   処理:
     1. AWS_PROFILE環境変数またはデフォルト（'default'）プロファイルから読み込む
     2. ~/.aws/credentialsファイルをパース
     3. AWS_ACCESS_KEY_IDとAWS_SECRET_ACCESS_KEYを環境変数に設定

   エラー処理:
     - ~/.aws/credentialsファイルが存在しない場合は警告を表示
     - プロファイルが存在しない場合は警告を表示
     - S3機能は利用できなくなるが、アプリケーション起動は継続

   セキュリティ:
     - 認証情報は環境変数にのみ保存（ログに出力しない）
     - ~/.aws/credentialsファイルの権限は600推奨"
  (handler-case
      (load-aws-credentials-from-profile)
    (error (e)
      (format t "~&[WARNING] Failed to load AWS credentials: ~A~%" e)
      (format t "~&[WARNING] S3 features will be unavailable.~%"))))

;; アプリケーション初期化時にAWS認証情報を読み込む
(initialize-aws-credentials)

(defclass <web> (<app>) ())
(defvar *app* (make-instance '<web>))

;;
;; Routing rules
;;

;; 認証API

(defroute ("/api/auth/register" :method :POST) (&rest params)
  "POST /api/auth/register - ユーザー登録"
  (register-handler params))

(defroute ("/api/auth/login" :method :POST) (&rest params)
  "POST /api/auth/login - ログイン"
  (login-handler params))

(defroute ("/api/auth/logout" :method :POST) (&rest params)
  "POST /api/auth/logout - ログアウト"
  (logout-handler params))

(defroute ("/api/auth/me" :method :GET) (&rest params)
  "GET /api/auth/me - 現在のユーザー情報"
  (me-handler params))

;; OAuth認証API

(defroute ("/api/auth/google" :method :GET) ()
  "GET /api/auth/google - Google OAuth認証開始"
  (google-auth-start))

(defroute ("/api/auth/google/callback" :method :GET) (&rest params)
  "GET /api/auth/google/callback - Google OAuth認証コールバック"
  (google-auth-callback params))

;; プロフィールAPI

(defroute ("/api/user/profile" :method :GET) (&rest params)
  "GET /api/user/profile - プロフィール情報取得"
  (get-profile-handler))

(defroute ("/api/user/profile" :method :PUT) (&rest params)
  "PUT /api/user/profile - プロフィール情報更新"
  (update-profile-handler))

;; アバターAPI

(defroute ("/api/user/avatar" :method :POST) (&rest params)
  "POST /api/user/avatar - アバター画像アップロード"
  (upload-avatar-handler))

(defroute ("/api/user/avatar" :method :DELETE) (&rest params)
  "DELETE /api/user/avatar - アバター画像削除"
  (delete-avatar-handler))

;; 投稿API

(defroute ("/api/posts" :method :POST) (&rest params)
  "POST /api/posts - 投稿作成"
  (create-post-handler params))

(defroute ("/api/posts" :method :GET) (&rest params)
  "GET /api/posts - 投稿一覧取得"
  (list-posts-handler params))

(defroute ("/api/posts/:id" :method :GET) (&key id)
  "GET /api/posts/:id - 投稿詳細取得"
  (get-post-handler (list :|id| id)))

(defroute ("/api/posts/:id" :method :PUT) (&key id)
  "PUT /api/posts/:id - 投稿更新"
  (update-post-handler (list :|id| id)))

(defroute ("/api/posts/:id" :method :DELETE) (&key id)
  "DELETE /api/posts/:id - 投稿削除"
  (delete-post-handler (list :|id| id)))

(defroute ("/api/posts/:id/publish" :method :PUT) (&key id)
  "PUT /api/posts/:id/publish - 下書き公開"
  (publish-post-handler (list :|id| id)))

(defroute ("/api/posts/:id/unpublish" :method :PUT) (&key id)
  "PUT /api/posts/:id/unpublish - 公開記事を下書きに戻す"
  (unpublish-post-handler (list :|id| id)))

;; CORS プリフライトリクエスト対応
(defroute ("/api/*" :method :OPTIONS) (&rest params)
  "OPTIONS /api/* - CORS プリフライトリクエスト"
  (declare (ignore params))
  (list 200
        '(:content-type "text/plain"
          :access-control-allow-origin "http://localhost:5173"
          :access-control-allow-credentials "true"
          :access-control-allow-methods "GET, POST, PUT, DELETE, OPTIONS"
          :access-control-allow-headers "Content-Type, Authorization"
          :access-control-max-age "86400")
        '("")))

;;
;; 静的ファイル配信ヘルパー関数
;;

(defun get-content-type (filename)
  "ファイル拡張子からContent-Typeを判定する"
  (let ((extension (pathname-type filename)))
    (cond
      ((string-equal extension "html") "text/html; charset=utf-8")
      ((string-equal extension "css")  "text/css; charset=utf-8")
      ((string-equal extension "js")   "application/javascript; charset=utf-8")
      ((string-equal extension "json") "application/json; charset=utf-8")
      ((string-equal extension "png")  "image/png")
      ((string-equal extension "jpg")  "image/jpeg")
      ((string-equal extension "jpeg") "image/jpeg")
      ((string-equal extension "gif")  "image/gif")
      ((string-equal extension "svg")  "image/svg+xml")
      ((string-equal extension "ico")  "image/x-icon")
      (t "application/octet-stream"))))

(defun serve-static-file (file-path)
  "静的ファイルを読み込んでHTTPレスポンスを返す"
  (if (and (probe-file file-path)
           (not (uiop:directory-pathname-p file-path)))
      ;; ファイルが存在する場合
      (list 200
            (list :content-type (get-content-type file-path))
            file-path)  ; Lack/Clack will handle file serving
      ;; ファイルが存在しない場合は404
      (list 404
            '(:content-type "text/plain")
            '("File not found"))))

;;
;; 静的ファイル配信ルーティング
;;

;; /assets/* ルート（JS/CSSファイル配信）
(defroute ("/assets/*" :method :GET) (&key splat)
  "GET /assets/* - 静的ファイル配信（JS/CSS）"
  (let ((file-path (merge-pathnames
                     (format nil "assets/~{~A~^/~}" splat)
                     *static-directory*)))
    (serve-static-file file-path)))

;; SPAフォールバックルート（すべてのパスでindex.htmlを返す）
;; ただし /api/* と実際のファイルは除外
(defroute "*" (&key splat)
  "GET * - SPAフォールバック（静的ファイルまたはindex.htmlを返す）"
  (let* ((path-string (format nil "~{~A~^/~}" splat))
         ;; 先頭のスラッシュを削除（絶対パスを避けるため）
         (relative-path (if (and (> (length path-string) 0)
                                  (char= (char path-string 0) #\/))
                             (subseq path-string 1)
                             path-string))
         (file-path (merge-pathnames relative-path *static-directory*)))
    ;; 実際のファイルが存在する場合はそれを返す
    (if (and (probe-file file-path)
             (not (uiop:directory-pathname-p file-path)))
        (serve-static-file file-path)
        ;; ファイルが存在しない場合はindex.htmlを返す（SPAルーティング）
        (let ((index-path (merge-pathnames "index.html" *static-directory*)))
          (if (probe-file index-path)
              (with-open-file (stream index-path :direction :input :element-type 'character)
                (let* ((length (file-length stream))
                       (content (make-string length)))
                  (read-sequence content stream)
                  (list 200
                        '(:content-type "text/html; charset=utf-8")
                        (list content))))
              ;; index.htmlが存在しない場合は404
              (list 404
                    '(:content-type "text/plain")
                    '("index.html not found. Please run: ./build.sh")))))))
