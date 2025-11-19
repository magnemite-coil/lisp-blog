(in-package :cl-user)
(defpackage lisp-blog.handler.auth
  (:use :cl :caveman2)
  (:import-from :lisp-blog.service.auth
                :register-user
                :authenticate-user
                :get-user-by-session)
  (:import-from :lisp-blog.middleware.session
                :delete-session)
  (:import-from :lisp-blog.util.json
                :json-success)
  (:import-from :lisp-blog.util.error
                :validation-error-response
                :auth-error-response
                :resource-error-response
                :condition-to-response
                :log-error)
  (:import-from :lisp-blog.util.conditions
                :lisp-blog-error
                :validation-error
                :authentication-error
                :resource-conflict-error)
  (:import-from :lisp-blog.model.user
                :user-id
                :user-username
                :user-created-at)
  (:import-from :jonathan
                :parse)
  (:import-from :lack.request
                :request-body-parameters
                :request-cookies)
  (:import-from :lisp-blog.util.env
                :get-env)
  (:export :register-handler
           :login-handler
           :logout-handler
           :me-handler))
(in-package :lisp-blog.handler.auth)

;;; ヘルパー関数

(defun get-json-param (params key)
  "JSONパラメータから値を取得"
  (cdr (assoc key params :test #'string=)))

(defun user-to-json (user)
  "userオブジェクトをJSON用のplistに変換"
  (list :|id| (user-id user)
        :|username| (user-username user)
        :|created_at| (format nil "~A" (user-created-at user))))

(defun set-session-cookie (session-id)
  "セッションIDをCookieに設定

   本番環境（PRODUCTION_MODE=true）では Secure 属性を追加し、
   HTTPS通信のみでクッキーを送信するようにする。"
  (let ((base-cookie (format nil "session_id=~A; Path=/; HttpOnly; SameSite=Lax; Max-Age=~A"
                             session-id
                             (* 7 24 60 60)))  ; 7日間
        (production-mode (get-env "PRODUCTION_MODE")))
    (if (and production-mode
             (or (string-equal production-mode "true")
                 (string-equal production-mode "1")))
        (format nil "~A; Secure" base-cookie)
        base-cookie)))

(defun get-session-id-from-cookies (cookies)
  "CookieからセッションIDを取得"
  (cdr (assoc "session_id" cookies :test #'string=)))

;;; APIハンドラー

(defun register-handler (params)
  "POST /api/auth/register - ユーザー登録

   リクエストボディ:
   {\"username\": \"testuser\", \"password\": \"password123\"}

   レスポンス:
   - 成功 (201): {\"success\": true, \"data\": {\"id\": 1, ...}}
   - 失敗 (400/409): {\"success\": false, \"error\": {...}}"
  (declare (ignore params))
  (handler-case
      (let* ((json-data (lack.request:request-body-parameters *request*))
             (username (get-json-param json-data "username"))
             (password (get-json-param json-data "password")))

        ;; 必須パラメータのチェック
        (unless (and username password)
          (let ((error-id (log-error
                           (make-condition 'validation-error
                                          :message "Username and password are required")
                           :handler-name "register-handler")))
            (return-from register-handler
              (multiple-value-bind (json status headers)
                  (validation-error-response "Username and password are required" :error-id error-id)
                (list status headers (list json))))))

        ;; ユーザー登録処理（Conditionベース）
        (let* ((result (register-user username password))
               (user (getf result :user))
               (session-id (getf result :session-id)))
          (multiple-value-bind (json status headers)
              (json-success (user-to-json user) :status 201)
            (list status
                  (append headers
                          (list :set-cookie (set-session-cookie session-id)))
                  (list json)))))

    ;; 構造化されたConditionのハンドリング
    (validation-error (e)
      (let ((error-id (log-error e :handler-name "register-handler")))
        (multiple-value-bind (json status headers)
            (condition-to-response e :error-id error-id)
          (list status headers (list json)))))

    (resource-conflict-error (e)
      (let ((error-id (log-error e :handler-name "register-handler")))
        (multiple-value-bind (json status headers)
            (condition-to-response e :error-id error-id)
          (list status headers (list json)))))

    (lisp-blog-error (e)
      (let ((error-id (log-error e :handler-name "register-handler")))
        (multiple-value-bind (json status headers)
            (condition-to-response e :error-id error-id)
          (list status headers (list json)))))

    ;; 予期しないエラー
    (error (e)
      (format t "Unexpected error in register-handler: ~A~%" e)
      (let ((error-id (log-error e :handler-name "register-handler")))
        (multiple-value-bind (json status headers)
            (validation-error-response "Invalid request" :error-id error-id)
          (list status headers (list json)))))))

(defun login-handler (params)
  "POST /api/auth/login - ログイン

   リクエストボディ:
   {\"username\": \"testuser\", \"password\": \"password123\"}

   レスポンス:
   - 成功 (200): {\"success\": true, \"data\": {\"id\": 1, ...}}
   - 失敗 (401): {\"success\": false, \"error\": {...}}"
  (declare (ignore params))
  (handler-case
      (let* ((json-data (lack.request:request-body-parameters *request*))
             (username (get-json-param json-data "username"))
             (password (get-json-param json-data "password")))

        ;; 必須パラメータのチェック
        (unless (and username password)
          (let ((error-id (log-error
                           (make-condition 'validation-error
                                          :message "Username and password are required")
                           :handler-name "login-handler")))
            (return-from login-handler
              (multiple-value-bind (json status headers)
                  (validation-error-response "Username and password are required" :error-id error-id)
                (list status headers (list json))))))

        ;; 認証処理（Conditionベース）
        (let* ((result (authenticate-user username password))
               (user (getf result :user))
               (session-id (getf result :session-id)))
          (multiple-value-bind (json status headers)
              (json-success (user-to-json user))
            (list status
                  (append headers
                          (list :set-cookie (set-session-cookie session-id)))
                  (list json)))))

    ;; 構造化されたConditionのハンドリング
    (authentication-error (e)
      (let ((error-id (log-error e :handler-name "login-handler")))
        (multiple-value-bind (json status headers)
            (condition-to-response e :error-id error-id)
          (list status headers (list json)))))

    (lisp-blog-error (e)
      (let ((error-id (log-error e :handler-name "login-handler")))
        (multiple-value-bind (json status headers)
            (condition-to-response e :error-id error-id)
          (list status headers (list json)))))

    ;; 予期しないエラー
    (error (e)
      (format t "Unexpected error in login-handler: ~A~%" e)
      (let ((error-id (log-error e :handler-name "login-handler")))
        (multiple-value-bind (json status headers)
            (validation-error-response "Invalid request" :error-id error-id)
          (list status headers (list json)))))))

(defun logout-handler (params)
  "POST /api/auth/logout - ログアウト

   Cookieからセッションを削除

   レスポンス:
   - 成功 (200): {\"success\": true, \"message\": \"Logged out successfully\"}
   - 失敗 (401): {\"success\": false, \"error\": {...}}"
  (declare (ignore params))
  (handler-case
      (let* ((cookies (lack.request:request-cookies *request*))
             (session-id (get-session-id-from-cookies cookies)))

        (unless session-id
          (let ((error-id (log-error
                           (make-condition 'authentication-error
                                          :message "Not authenticated"
                                          :code :auth-required)
                           :handler-name "logout-handler")))
            (return-from logout-handler
              (multiple-value-bind (json status headers)
                  (auth-error-response :required :message "Not authenticated" :error-id error-id)
                (list status headers (list json))))))

        (delete-session session-id)

        (multiple-value-bind (json status headers)
            (json-success nil :message "Logged out successfully")
          (list status headers (list json))))

    ;; 構造化されたConditionのハンドリング
    (authentication-error (e)
      (let ((error-id (log-error e :handler-name "logout-handler")))
        (multiple-value-bind (json status headers)
            (condition-to-response e :error-id error-id)
          (list status headers (list json)))))

    (lisp-blog-error (e)
      (let ((error-id (log-error e :handler-name "logout-handler")))
        (multiple-value-bind (json status headers)
            (condition-to-response e :error-id error-id)
          (list status headers (list json)))))

    ;; 予期しないエラー
    (error (e)
      (format t "Unexpected error in logout-handler: ~A~%" e)
      (let ((error-id (log-error e :handler-name "logout-handler")))
        (multiple-value-bind (json status headers)
            (auth-error-response :required :message "Logout failed" :error-id error-id)
          (list status headers (list json)))))))

(defun me-handler (params)
  "GET /api/auth/me - 現在のユーザー情報を取得

   Cookieからセッションを取得して、ユーザー情報を返す

   レスポンス:
   - 成功 (200): {\"success\": true, \"data\": {\"id\": 1, ...}}
   - 失敗 (401): {\"success\": false, \"error\": {...}}"
  (declare (ignore params))
  (handler-case
      (let* ((cookies (lack.request:request-cookies *request*))
             (session-id (get-session-id-from-cookies cookies)))

        (unless session-id
          (let ((error-id (log-error
                           (make-condition 'authentication-error
                                          :message "Not authenticated"
                                          :code :auth-required)
                           :handler-name "me-handler")))
            (return-from me-handler
              (multiple-value-bind (json status headers)
                  (auth-error-response :required :message "Not authenticated" :error-id error-id)
                (list status headers (list json))))))

        (let ((user (get-user-by-session session-id)))
          (if user
              (multiple-value-bind (json status headers)
                  (json-success (user-to-json user))
                (list status headers (list json)))
              (let ((error-id (log-error
                               (make-condition 'authentication-error
                                              :message "Session expired or invalid"
                                              :code :auth-session-expired)
                               :handler-name "me-handler")))
                (multiple-value-bind (json status headers)
                    (auth-error-response :session-expired :message "Session expired or invalid" :error-id error-id)
                  (list status headers (list json)))))))

    ;; 構造化されたConditionのハンドリング
    (authentication-error (e)
      (let ((error-id (log-error e :handler-name "me-handler")))
        (multiple-value-bind (json status headers)
            (condition-to-response e :error-id error-id)
          (list status headers (list json)))))

    (lisp-blog-error (e)
      (let ((error-id (log-error e :handler-name "me-handler")))
        (multiple-value-bind (json status headers)
            (condition-to-response e :error-id error-id)
          (list status headers (list json)))))

    ;; 予期しないエラー
    (error (e)
      (format t "Unexpected error in me-handler: ~A~%" e)
      (let ((error-id (log-error e :handler-name "me-handler")))
        (multiple-value-bind (json status headers)
            (auth-error-response :required :message "Failed to get user info" :error-id error-id)
          (list status headers (list json)))))))
