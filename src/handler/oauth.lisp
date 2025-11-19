(in-package :cl-user)
(defpackage lisp-blog.handler.oauth
  (:use :cl :caveman2)
  (:import-from :lisp-blog.util.oauth
                :generate-oauth-state
                :make-google-auth-url)
  (:import-from :lisp-blog.service.oauth
                :process-google-callback)
  (:import-from :lisp-blog.util.error
                :log-error)
  (:import-from :lisp-blog.model.user
                :user-id
                :user-username)
  (:import-from :lisp-blog.middleware.session
                :*redis-connection*)
  (:import-from :lack.request
                :request-parameters)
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

(defparameter *oauth-state-ttl* 600
  "OAuth stateパラメータの有効期限（秒）: 10分")

;;; ヘルパー関数

(defun get-query-param (params key)
  "クエリパラメータから値を取得
   params: クエリパラメータ（alist）
   key: キー（文字列）
   戻り値: 値または NIL"
  (cdr (assoc key params :test #'string=)))

(defun oauth-state-key (state)
  "OAuth state用のRedisキーを生成"
  (format nil "oauth:state:~A" state))

(defun set-oauth-state (state)
  "OAuth stateをRedisに保存（10分間有効）"
  (let ((key (oauth-state-key state)))
    (format t "~&[OAuth] Redisに保存: ~A~%" key)
    (redis:red-setex key *oauth-state-ttl* "1")
    (format t "~&[OAuth] 保存完了~%")))

(defun verify-oauth-state (state)
  "OAuth stateが有効かRedisでチェック"
  (when state
    (let* ((key (oauth-state-key state))
           (exists (redis:red-get key)))
      (format t "~&[OAuth] state検証: ~A -> ~A~%" key exists)
      (not (null exists)))))

(defun delete-oauth-state (state)
  "OAuth stateをRedisから削除"
  (redis:red-del (oauth-state-key state)))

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
   2. stateをRedisに保存（10分間有効）
   3. Google認証URLを生成
   4. Google認証ページにリダイレクト

   レスポンス:
     HTTPステータス 302 (Found)
     Location: Google認証URL"
  ;; 1. CSRF対策用のstateパラメータを生成
  (let ((state (generate-oauth-state)))

    ;; 2. stateをRedisに保存
    (set-oauth-state state)

    ;; 3. Google認証URLを生成
    (let ((auth-url (make-google-auth-url state)))

      ;; 4. Google認証ページにリダイレクト
      (setf (response-status *response*) 302)
      (setf (getf (response-headers *response*) :location) auth-url)
      nil)))


(defun google-auth-callback (params)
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
     - auth_error: 認証処理エラー

   params: リクエストパラメータ（無視される）"
  (declare (ignore params))

  ;; クエリパラメータを取得
  (let* ((query-params (lack.request:request-parameters *request*))
         (code (get-query-param query-params "code"))
         (state (get-query-param query-params "state"))
         (error (get-query-param query-params "error")))

    (format t "~&[OAuth] コールバック受信: code=~A state=~A error=~A~%"
            (if code "***" "nil")
            state
            error)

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
          (delete-oauth-state state)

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
        (let ((error-id (log-error e :handler-name "google-auth-callback")))
          (format t "~&[OAuth] 認証処理エラー: ~A (error_id: ~A)~%" e error-id)
          (setf (response-status *response*) 302)
          (setf (getf (response-headers *response*) :location)
                (format nil "/login?error=auth_error&error_id=~A" error-id))
          nil)))))
