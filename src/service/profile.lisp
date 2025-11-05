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
                :user-avatar-url
                :user-twitter-url
                :user-github-url
                :user-website-url
                :user-created-at
                :user-updated-at)
  (:import-from :lisp-blog.util.conditions
                :validation-error
                :resource-not-found-error)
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
  "プロフィール更新のバリデーション"
  (when (and display-name (zerop (length (string-trim '(#\Space #\Tab #\Newline) display-name))))
    (error 'validation-error
           :message "Display name cannot be empty"))
  (when (and bio (> (length bio) 500))
    (error 'validation-error
           :message "Bio must be 500 characters or less"))
  (when (and twitter-url (> (length twitter-url) 500))
    (error 'validation-error
           :message "Twitter URL is too long"))
  (when (and github-url (> (length github-url) 500))
    (error 'validation-error
           :message "GitHub URL is too long"))
  (when (and website-url (> (length website-url) 500))
    (error 'validation-error
           :message "Website URL is too long")))

(defun update-user-profile (user-id &key display-name bio avatar-url
                                         twitter-url github-url website-url)
  "ユーザープロフィールを更新"
  (validate-profile-update display-name bio twitter-url github-url website-url)

  (let ((user (find-dao 'user :id user-id)))
    (unless user
      (error 'resource-not-found-error
             :message "User not found"))

    ;; 各フィールドを更新（nilでない場合のみ）
    (when display-name
      (setf (user-display-name user) display-name))
    (when bio
      (setf (user-bio user) bio))
    (when avatar-url
      (setf (user-avatar-url user) avatar-url))
    (when twitter-url
      (setf (user-twitter-url user) twitter-url))
    (when github-url
      (setf (user-github-url user) github-url))
    (when website-url
      (setf (user-website-url user) website-url))

    ;; データベースに保存
    (save-dao user)
    user))
