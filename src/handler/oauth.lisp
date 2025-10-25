(in-package :cl-user)
(defpackage lisp-blog.handler.oauth
  (:use :cl :caveman2)
  (:import-from :lisp-blog.util.oauth
                :generate-oauth-state
                :make-google-auth-url)
  (:import-from :lisp-blog.service.oauth
                :process-google-callback)
  (:import-from :lisp-blog.model.user
                :user-id
                :user-username)
  (:import-from :lack.response
                :response-headers
                :response-status
                :response-body)
  (:import-from :jonathan
                :to-json)
  (:export :google-auth-start
           :google-auth-callback))
(in-package :lisp-blog.handler.oauth)

;;; OAuth認証ハンドラー
;;;
;;; このモジュールは、Google OAuth認証のHTTPハンドラーを実装します。
;;; - GET /api/auth/google: Google認証開始
;;; - GET /api/auth/google/callback: Google認証コールバック

(defun start-session-if-needed ()
  "セッションが開始されていない場合は開始する"
  (unless (lack.session:session-id)
    (lack.session:start-session)))

(defun set-session-value (key value)
  "セッションに値を設定する"
  (start-session-if-needed)
  (setf (lack.session:session-value key) value))

(defun get-session-value (key)
  "セッションから値を取得する"
  (lack.session:session-value key))

(defun delete-session-value (key)
  "セッションから値を削除する"
  (setf (lack.session:session-value key) nil))

(defun set-session-cookie (session-id)
  "セッションクッキーを設定する"
  (setf (getf (response-headers *response*) :set-cookie)
        (format nil "session_id=~A; Path=/; HttpOnly; SameSite=Lax; Max-Age=~D"
                session-id
                (* 7 24 60 60))))  ; 7日間

(defun google-auth-start ()
  "Google OAuth認証を開始する

   処理フロー:
   1. CSRF対策用のstateパラメータを生成
   2. stateをセッションに保存
   3. Google認証URLを生成
   4. Google認証ページにリダイレクト

   レスポンス:
     HTTPステータス 302 (Found)
     Location: Google認証URL"
  ;; 1. CSRF対策用のstateパラメータを生成
  (let ((state (generate-oauth-state)))

    ;; 2. stateをセッションに保存
    (set-session-value :oauth-state state)

    ;; 3. Google認証URLを生成
    (let ((auth-url (make-google-auth-url state)))

      ;; 4. Google認証ページにリダイレクト
      (setf (response-status *response*) 302)
      (setf (getf (response-headers *response*) :location) auth-url)
      nil)))

(defun verify-oauth-state (received-state)
  "stateパラメータを検証する（CSRF対策）

   引数:
     received-state - Googleから返されたstateパラメータ

   戻り値:
     検証成功時はt、失敗時はnil"
  (let ((stored-state (get-session-value :oauth-state)))
    (and stored-state
         (string= stored-state received-state))))

(defun google-auth-callback (&key code state error)
  "Google OAuth認証のコールバックを処理する

   クエリパラメータ:
     code - 認証コード（成功時）
     state - CSRF対策用のstateパラメータ
     error - エラーコード（失敗時）

   処理フロー:
   1. エラーチェック
   2. stateパラメータの検証（CSRF対策）
   3. 認証コードの処理（サービス層に委譲）
   4. セッション作成
   5. フロントエンドにリダイレクト

   成功時のレスポンス:
     HTTPステータス 302 (Found)
     Location: /dashboard
     Set-Cookie: session_id=...

   エラー時のレスポンス:
     HTTPステータス 302 (Found)
     Location: /login?error=...

   エラーコード:
     - access_denied: ユーザーが認証を拒否
     - csrf_error: CSRF攻撃の可能性
     - auth_error: 認証処理エラー"
  (handler-case
      (progn
        ;; 1. エラーチェック
        (when error
          (format t "~&[OAuth] エラー: ~A~%" error)
          (setf (response-status *response*) 302)
          (setf (getf (response-headers *response*) :location)
                (format nil "/login?error=~A" error))
          (return-from google-auth-callback nil))

        ;; 2. stateパラメータの検証（CSRF対策）
        (unless (verify-oauth-state state)
          (format t "~&[OAuth] CSRF検証失敗~%")
          (setf (response-status *response*) 302)
          (setf (getf (response-headers *response*) :location)
                "/login?error=csrf_error")
          (return-from google-auth-callback nil))

        ;; stateは使い終わったので削除
        (delete-session-value :oauth-state)

        ;; 3. 認証コードの処理（サービス層に委譲）
        (let* ((result (process-google-callback code))
               (user (car result))
               (session-id (cdr result)))

          (format t "~&[OAuth] 認証成功: ユーザー=~A, セッションID=~A~%"
                  (user-username user) session-id)

          ;; 4. セッションクッキーを設定
          (set-session-cookie session-id)

          ;; 5. フロントエンドにリダイレクト
          (setf (response-status *response*) 302)
          (setf (getf (response-headers *response*) :location) "/dashboard")
          nil))

    ;; エラーハンドリング
    (error (e)
      (format t "~&[OAuth] 認証処理エラー: ~A~%" e)
      (setf (response-status *response*) 302)
      (setf (getf (response-headers *response*) :location)
            "/login?error=auth_error")
      nil)))
