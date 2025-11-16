(in-package :cl-user)
(defpackage lisp-blog.service.profile
  (:use :cl)
  (:import-from :mito
                :find-dao
                :save-dao)
  (:import-from :lisp-blog.model.user
                :user
                :user-id
                :user-username
                :user-display-name
                :user-bio
                :user-twitter-url
                :user-github-url
                :user-website-url
                :user-created-at
                :user-updated-at)
  (:import-from :lisp-blog.util.conditions
                :validation-error
                :resource-not-found-error)
  (:import-from :lisp-blog.util.validation
                :validate-https-url
                :sanitize-bio)
  (:export :get-user-profile
           :update-user-profile))
(in-package :lisp-blog.service.profile)

;;; プロフィール取得

(defun get-user-profile (user-id)
  "ユーザーIDからプロフィール情報を取得"
  (let ((user (find-dao 'user :id user-id)))
    (unless user
      (error 'resource-not-found-error
             :message "User not found"))
    user))

;;; プロフィール更新

(defun validate-profile-update (display-name bio twitter-url github-url website-url)
  "プロフィール更新のバリデーション（多層防御: 入力層）"
  ;; display_name check
  (when (and display-name (zerop (length (string-trim '(#\Space #\Tab #\Newline) display-name))))
    (error 'validation-error
           :message "Display name cannot be empty"))
  (when (and display-name (> (length display-name) 100))
    (error 'validation-error
           :message "Display name must be 100 characters or less"))

  ;; bio check
  (when (and bio (> (length bio) 500))
    (error 'validation-error
           :message "Bio must be 500 characters or less"))

  ;; URL validation (HTTPS only, XSS prevention)
  (validate-https-url twitter-url "Twitter URL")
  (validate-https-url github-url "GitHub URL")
  (validate-https-url website-url "Website URL"))

(defun update-user-profile (user-id &key display-name bio
                                         twitter-url github-url website-url)
  "ユーザープロフィールを更新（多層防御: サービス層）

   注意: v2.0以降、アバター画像は専用サービス（lisp-blog.service.avatar）で更新します"
  ;; 1. Validation (input layer)
  (validate-profile-update display-name bio twitter-url github-url website-url)

  (let ((user (find-dao 'user :id user-id)))
    (unless user
      (error 'resource-not-found-error
             :message "User not found"))

    ;; 2. Sanitize and update (storage layer)
    ;; display_name: trim only (no HTML escape for display name)
    (when display-name
      (setf (user-display-name user) (string-trim '(#\Space #\Tab) display-name)))

    ;; bio: sanitize HTML tags, preserve newlines
    (when bio
      (setf (user-bio user) (sanitize-bio bio)))

    ;; URLs: already validated (HTTPS only, javascript: rejected)
    (when twitter-url
      (setf (user-twitter-url user) twitter-url))
    (when github-url
      (setf (user-github-url user) github-url))
    (when website-url
      (setf (user-website-url user) website-url))

    ;; 3. Save to database
    (save-dao user)
    user))
