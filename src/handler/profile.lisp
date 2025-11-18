(in-package :cl-user)
(defpackage lisp-blog.handler.profile
  (:use :cl :caveman2)
  (:import-from :lisp-blog.service.profile
                :get-user-profile
                :update-user-profile)
  (:import-from :lisp-blog.service.auth
                :get-user-by-session)
  (:import-from :lisp-blog.service.avatar
                :get-avatar-presigned-url)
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
                :resource-not-found-error)
  (:import-from :lisp-blog.model.user
                :user-id
                :user-username
                :user-display-name
                :user-bio
                :user-avatar-s3-key
                :user-avatar-updated-at
                :user-twitter-url
                :user-github-url
                :user-website-url
                :user-created-at
                :user-updated-at)
  (:import-from :jonathan
                :parse)
  (:import-from :lack.request
                :request-body-parameters
                :request-cookies)
  (:export :get-profile-handler
           :update-profile-handler))
(in-package :lisp-blog.handler.profile)

;;; ヘルパー関数

(defun get-json-param (params key)
  "JSONパラメータから値を取得"
  (cdr (assoc key params :test #'string=)))

(defun get-session-id ()
  "Cookieからセッション IDを取得"
  (let* ((cookies (request-cookies *request*))
         (session-cookie (cdr (assoc "session_id" cookies :test #'string=))))
    session-cookie))

(defun require-auth ()
  "認証が必要なエンドポイントで使用。Userオブジェクトを返す。"
  (let ((session-id (get-session-id)))
    (unless session-id
      (error 'authentication-error
             :message "Not authenticated"))
    (let ((user (get-user-by-session session-id)))
      (unless user
        (error 'authentication-error
               :message "Invalid session"))
      user)))

(defun user-to-json (user)
  "userオブジェクトをJSON用のplistに変換（v2.0: 署名付きURL動的生成）"
  (list :|id| (user-id user)
        :|username| (user-username user)
        :|display_name| (or (user-display-name user) :null)
        :|bio| (or (user-bio user) :null)
        :|avatar_url| (or (get-avatar-presigned-url (user-avatar-s3-key user)) :null)
        :|avatar_updated_at| (if (user-avatar-updated-at user)
                                 (format nil "~A" (user-avatar-updated-at user))
                                 :null)
        :|twitter_url| (or (user-twitter-url user) :null)
        :|github_url| (or (user-github-url user) :null)
        :|website_url| (or (user-website-url user) :null)
        :|created_at| (format nil "~A" (user-created-at user))
        :|updated_at| (format nil "~A" (user-updated-at user))))

;;; ハンドラー

(defun get-profile-handler ()
  "GET /api/user/profile - ログイン中ユーザーのプロフィールを取得"
  (handler-case
      (let ((user (require-auth)))
        (json-success (user-to-json user)))
    (lisp-blog-error (e)
      (let ((error-id (log-error e :handler-name "get-profile-handler")))
        (condition-to-response e :error-id error-id)))
    (error (e)
      (format t "Unexpected error in profile handler: ~A~%" e)
      (let ((error-id (log-error e :handler-name "get-profile-handler")))
        (multiple-value-bind (json status headers)
            (validation-error-response "Internal server error" :error-id error-id)
          (list status headers (list json)))))))

(defun update-profile-handler ()
  "PUT /api/user/profile - ログイン中ユーザーのプロフィールを更新

   注意: v2.0以降、アバター画像は専用エンドポイント（POST /api/user/avatar）で更新します"
  (handler-case
      (let* ((user (require-auth))
             (user-id (user-id user))
             (params (request-body-parameters *request*))
             (display-name (get-json-param params "display_name"))
             (bio (get-json-param params "bio"))
             (twitter-url (get-json-param params "twitter_url"))
             (github-url (get-json-param params "github_url"))
             (website-url (get-json-param params "website_url")))

        (let ((updated-user (update-user-profile user-id
                                                  :display-name display-name
                                                  :bio bio
                                                  :twitter-url twitter-url
                                                  :github-url github-url
                                                  :website-url website-url)))
          (json-success (user-to-json updated-user))))
    (lisp-blog-error (e)
      (let ((error-id (log-error e :handler-name "update-profile-handler")))
        (condition-to-response e :error-id error-id)))
    (error (e)
      (format t "Unexpected error in profile handler: ~A~%" e)
      (let ((error-id (log-error e :handler-name "update-profile-handler")))
        (multiple-value-bind (json status headers)
            (validation-error-response "Internal server error" :error-id error-id)
          (list status headers (list json)))))))
