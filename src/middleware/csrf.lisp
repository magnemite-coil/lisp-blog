(in-package :cl-user)
(defpackage lisp-blog.middleware.csrf
  (:use :cl)
  (:import-from :lisp-blog.util.csrf
                :generate-csrf-token
                :verify-csrf-token)
  (:import-from :lisp-blog.util.json
                :json-error-with-code)
  (:import-from :cl-ppcre
                :scan
                :split)
  (:export :csrf-protection-middleware
           :*csrf-excluded-paths*))
(in-package :lisp-blog.middleware.csrf)

;;; 設定

(defparameter *csrf-excluded-paths*
  '("^/api/auth/login$"
    "^/api/auth/register$"
    "^/api/auth/google"
    "^/static/.*"
    "^/assets/.*")
  "CSRF保護を適用しないパスのリスト（正規表現）

   理由:
   - /api/auth/login, /api/auth/register: 初回アクセスでトークンがない
   - /api/auth/google: OAuth認証フロー（トークン取得前）
   - /static/*, /assets/*: 静的ファイル（GET専用）")

;;; ヘルパー関数

(defun path-excluded-p (path)
  "パスがCSRF保護の除外対象かチェック

   引数:
     path - リクエストパス（文字列）

   戻り値:
     T（除外対象） または NIL（保護対象）"
  (some (lambda (pattern)
          (cl-ppcre:scan pattern path))
        *csrf-excluded-paths*))

(defun get-csrf-token-from-cookie (env)
  "envからCSRFトークンCookieを取得

   引数:
     env - Lackリクエスト環境

   戻り値:
     CSRFトークン文字列 または NIL"
  (let ((cookie-header (gethash "cookie" (getf env :headers))))
    (when cookie-header
      ;; Cookie: csrf_token=xxxx; other=yyyy 形式をパース
      (let ((cookies (cl-ppcre:split ";\\s*" cookie-header)))
        (loop for cookie in cookies
              for (name value) = (cl-ppcre:split "=" cookie :limit 2)
              when (string= name "csrf_token")
                return value)))))

(defun get-csrf-token-from-header (env)
  "envからCSRFトークンヘッダーを取得

   引数:
     env - Lackリクエスト環境

   戻り値:
     CSRFトークン文字列 または NIL"
  (gethash "x-csrf-token" (getf env :headers)))

(defun set-csrf-cookie-header (token)
  "CSRFトークンをCookieに設定するSet-Cookieヘッダーを生成

   引数:
     token - CSRFトークン文字列

   戻り値:
     Set-Cookieヘッダー文字列

   Cookie属性:
   - Path=/: 全パスで有効
   - SameSite=Strict: クロスサイトリクエストでは送信されない
   - Max-Age=86400: 24時間有効
   - Secure: HTTPS通信のみ（本番環境）
   - HttpOnly: 意図的に設定しない（理由は下記）

   ⚠️ セキュリティ上の注意:
   Double Submit Cookie方式では、フロントエンドがCookieからトークンを読み取り、
   HTTPヘッダー（X-CSRF-Token）に含めて送信する必要があります。
   そのため、HttpOnly属性は意図的に設定していません。
   フロントエンドは document.cookie でトークンにアクセスできます。"
  (let ((production-mode (uiop:getenv "PRODUCTION_MODE")))
    (if (and production-mode
             (or (string-equal production-mode "true")
                 (string-equal production-mode "1")))
        ;; 本番環境: Secure属性を追加
        (format nil "csrf_token=~A; Path=/; SameSite=Strict; Max-Age=86400; Secure"
                token)
        ;; 開発環境: Secure属性なし
        (format nil "csrf_token=~A; Path=/; SameSite=Strict; Max-Age=86400"
                token))))

(defun make-csrf-error-response ()
  "CSRF検証失敗時のエラーレスポンスを生成

   戻り値:
     (status headers body) のリスト"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.json:json-error-with-code
       "CSRF_TOKEN_INVALID"
       "CSRF token is invalid or missing"
       :status 403)
    (list status headers (list json))))

;;; ミドルウェア本体

(defun csrf-protection-middleware (app)
  "CSRF保護ミドルウェア（Double Submit Cookie方式）

   動作:
   1. GETリクエスト時:
      - CSRFトークンがCookieに存在しない場合、新規生成してSet-Cookie
   2. POST/PUT/DELETE/PATCHリクエスト時:
      - パスが除外対象の場合はスキップ
      - CookieとHTTPヘッダー（X-CSRF-Token）のトークンを照合
      - 不一致または欠落の場合は403 Forbiddenを返す

   使用方法:
     (lack:builder
      :csrf-protection-middleware
      app)"
  (lambda (env)
    (let* ((method (getf env :request-method))
           (path (getf env :path-info))
           (csrf-cookie (get-csrf-token-from-cookie env))
           (csrf-header (get-csrf-token-from-header env)))

      (cond
        ;; GETリクエストの場合: トークン生成・設定
        ((eq method :get)
         (let ((token (or csrf-cookie (generate-csrf-token))))
           (let ((response (funcall app env)))
             (destructuring-bind (status headers body) response
               (if csrf-cookie
                   ;; トークンが既に存在する場合はそのまま
                   response
                   ;; トークンが存在しない場合は新規生成してSet-Cookie
                   (list status
                         (append headers
                                 (list :set-cookie (set-csrf-cookie-header token)))
                         body))))))

        ;; POST/PUT/DELETE/PATCHリクエストの場合: トークン検証
        ((member method '(:post :put :delete :patch))
         (if (path-excluded-p path)
             ;; 除外対象パス: 検証スキップ
             (funcall app env)
             ;; 保護対象パス: トークン検証
             (if (verify-csrf-token csrf-cookie csrf-header)
                 ;; 検証OK: アプリケーション実行
                 (funcall app env)
                 ;; 検証NG: 403エラー
                 (make-csrf-error-response))))

        ;; その他のメソッド（OPTIONS等）: スキップ
        (t
         (funcall app env))))))
