(in-package :cl-user)
(defpackage lisp-blog.model.user
  (:use :cl :mito)
  (:export :user
           :user-id
           :user-username
           :user-password
           :user-email
           :user-google-id
           :user-display-name
           :user-bio
           :user-avatar-s3-key
           :user-avatar-updated-at
           :user-twitter-url
           :user-github-url
           :user-website-url
           :user-created-at
           :user-updated-at))
(in-package :lisp-blog.model.user)

(deftable user ()
  ((username :col-type (:varchar 50)
             :initarg :username
             :accessor user-username
             :documentation "ログインに使用するユーザー名（一意）")
   (password :col-type (:varchar 255)
             :initarg :password
             :initform nil
             :accessor user-password
             :documentation "PBKDF2でハッシュ化されたパスワード（OAuth認証の場合はnil）")
   (email :col-type (or (:varchar 255) :null)
          :initarg :email
          :initform nil
          :accessor user-email
          :documentation "メールアドレス（OAuth認証用）")
   (google-id :col-type (or (:varchar 255) :null)
              :initarg :google-id
              :initform nil
              :accessor user-google-id
              :documentation "GoogleユーザーID（OAuth認証用）")
   (display-name :col-type (or (:varchar 100) :null)
                 :initarg :display-name
                 :initform nil
                 :accessor user-display-name
                 :documentation "表示名（未設定時はusernameを使用）")
   (bio :col-type (or :text :null)
        :initarg :bio
        :initform nil
        :accessor user-bio
        :documentation "ユーザーの自己紹介（最大500文字）")
   (avatar-s3-key :col-type (or (:varchar 500) :null)
                  :initarg :avatar-s3-key
                  :initform nil
                  :accessor user-avatar-s3-key
                  :documentation "アバター画像のS3オブジェクトキー（パスのみ、URLではない）
例: avatar/123/2025-01-30-a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b.jpg")
   (avatar-updated-at :col-type (or :timestamp :null)
                      :initarg :avatar-updated-at
                      :initform nil
                      :accessor user-avatar-updated-at
                      :documentation "アバター画像の最終更新日時")
   (twitter-url :col-type (or (:varchar 500) :null)
                :initarg :twitter-url
                :initform nil
                :accessor user-twitter-url
                :documentation "TwitterプロフィールURL")
   (github-url :col-type (or (:varchar 500) :null)
               :initarg :github-url
               :initform nil
               :accessor user-github-url
               :documentation "GitHubプロフィールURL")
   (website-url :col-type (or (:varchar 500) :null)
                :initarg :website-url
                :initform nil
                :accessor user-website-url
                :documentation "個人ウェブサイトURL"))
  (:unique-keys username)
  (:documentation "システムユーザーモデル"))

;;; アクセサー関数（Mitoが自動生成するフィールド用）

(defun user-id (user)
  "userのIDを取得"
  (mito:object-id user))

(defun user-created-at (user)
  "userの作成日時を取得"
  (slot-value user 'mito.dao.mixin::created-at))

(defun user-updated-at (user)
  "userの更新日時を取得"
  (slot-value user 'mito.dao.mixin::updated-at))
