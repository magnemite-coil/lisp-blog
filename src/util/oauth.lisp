(in-package :cl-user)
(defpackage lisp-blog.util.oauth
  (:use :cl)
  (:import-from :lisp-blog.util.env
                :get-google-client-id
                :get-google-client-secret
                :get-google-redirect-uri)
  (:import-from :lisp-blog.util.http-client
                :safe-post
                :safe-get)
  (:import-from :lisp-blog.util.conditions
                :system-error)
  (:import-from :ironclad
                :random-data)
  (:import-from :cl-base64
                :usb8-array-to-base64-string)
  (:import-from :quri
                :url-encode
                :make-uri
                :render-uri)
  (:import-from :jonathan
                :parse)
  (:export :generate-oauth-state
           :make-google-auth-url
           :exchange-code-for-token
           :get-google-user-info))
(in-package :lisp-blog.util.oauth)

;;; OAuth 2.0認証ユーティリティ
;;;
;;; このモジュールは、Google OAuth 2.0認証に必要な機能を提供します。
;;; - CSRF対策（stateパラメータ）
;;; - Google認証URL生成
;;; - アクセストークン取得
;;; - ユーザー情報取得

;;; Google OAuth 2.0のエンドポイント

(defparameter *google-auth-url* "https://accounts.google.com/o/oauth2/v2/auth"
  "Google OAuth 2.0認証エンドポイント")

(defparameter *google-token-url* "https://oauth2.googleapis.com/token"
  "Google OAuth 2.0トークンエンドポイント")

(defparameter *google-userinfo-url* "https://www.googleapis.com/oauth2/v2/userinfo"
  "Google OAuth 2.0ユーザー情報エンドポイント")

(defparameter *google-scopes*
  '("openid" "profile" "email")
  "Google OAuth 2.0で要求するスコープ")

;;; CSRF対策: stateパラメータの生成と検証

(defun generate-oauth-state ()
  "CSRF対策用のランダムなstate文字列を生成する（32バイト = 256ビット）

   戻り値:
     Base64エンコードされたランダム文字列

   使用例:
     (generate-oauth-state)
     ;=> \"a1b2c3d4e5f6g7h8i9j0k1l2m3n4o5p6q7r8s9t0u1v2w3x4y5z6\""
  (let ((random-bytes (ironclad:random-data 32)))
    (cl-base64:usb8-array-to-base64-string random-bytes)))

(defun make-google-auth-url (state)
  "Google OAuth 2.0認証URLを生成する

   引数:
     state - CSRF対策用のstateパラメータ（文字列）

   戻り値:
     Google認証ページのURL（文字列）

   使用例:
     (make-google-auth-url \"abc123\")
     ;=> \"https://accounts.google.com/o/oauth2/v2/auth?client_id=...&redirect_uri=...&response_type=code&scope=openid+profile+email&state=abc123\""
  (let* ((client-id (get-google-client-id))
         (redirect-uri (get-google-redirect-uri))
         (scope (format nil "~{~A~^ ~}" *google-scopes*))
         (uri (quri:make-uri
               :scheme "https"
               :host "accounts.google.com"
               :path "/o/oauth2/v2/auth"
               :query `(("client_id" . ,client-id)
                       ("redirect_uri" . ,redirect-uri)
                       ("response_type" . "code")
                       ("scope" . ,scope)
                       ("state" . ,state)
                       ("access_type" . "offline")
                       ("prompt" . "consent")))))
    (quri:render-uri uri)))

;;; アクセストークンの取得

(defun exchange-code-for-token (code)
  "認証コードをアクセストークンに交換する（エラーハンドリング付き）

   引数:
     code - Googleから返された認証コード（文字列）

   戻り値:
     成功時: アクセストークン情報を含むハッシュテーブル
     - access_token: アクセストークン
     - token_type: トークンタイプ（通常は \"Bearer\"）
     - expires_in: 有効期限（秒）
     - id_token: IDトークン（オプション）

   エラー:
     - validation-error: 無効な認証コード（400エラー）
     - authentication-error: 認証失敗（401エラー）
     - system-error: 通信エラー、サーバーエラー、またはJSONパースエラー"
  (let* ((client-id (get-google-client-id))
         (client-secret (get-google-client-secret))
         (redirect-uri (get-google-redirect-uri))
         (response (safe-post *google-token-url*
                             :content `(("code" . ,code)
                                       ("client_id" . ,client-id)
                                       ("client_secret" . ,client-secret)
                                       ("redirect_uri" . ,redirect-uri)
                                       ("grant_type" . "authorization_code"))
                             :headers '(("Content-Type" . "application/x-www-form-urlencoded"))
                             :timeout 10
                             :max-retries 1)))
    ;; JSONパースエラーも適切に処理
    (handler-case
        (jonathan:parse response)
      (error (e)
        (format *error-output* "~&[ERROR] Failed to parse token response: ~A~%" e)
        (error 'system-error
               :message "Invalid response from authentication server")))))

;;; ユーザー情報の取得

(defun get-google-user-info (access-token)
  "アクセストークンを使ってGoogleからユーザー情報を取得する（エラーハンドリング付き）

   引数:
     access-token - アクセストークン（文字列）

   戻り値:
     成功時: ユーザー情報を含むハッシュテーブル
     - id: GoogleユーザーID
     - email: メールアドレス
     - verified_email: メールが認証済みか（t/nil）
     - name: 表示名
     - given_name: 名
     - family_name: 姓
     - picture: プロフィール画像URL
     - locale: ロケール

   エラー:
     - authentication-error: 無効なトークン（401エラー）
     - system-error: 通信エラー、サーバーエラー、またはJSONパースエラー"
  (let ((response (safe-get *google-userinfo-url*
                           :headers `(("Authorization" . ,(format nil "Bearer ~A" access-token)))
                           :timeout 10
                           :max-retries 1)))
    ;; JSONパースエラーも適切に処理
    (handler-case
        (jonathan:parse response)
      (error (e)
        (format *error-output* "~&[ERROR] Failed to parse user info response: ~A~%" e)
        (error 'system-error
               :message "Invalid response from authentication server")))))

;;; デバッグ用ヘルパー

(defun test-google-auth-url ()
  "Google認証URLをテスト生成する（デバッグ用）"
  (let ((state (generate-oauth-state)))
    (format t "~&State: ~A~%" state)
    (format t "~&Auth URL: ~A~%" (make-google-auth-url state))
    state))
