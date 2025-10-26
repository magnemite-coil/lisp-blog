(in-package :cl-user)
(defpackage lisp-blog.model.user
  (:use :cl :mito)
  (:export :user
           :user-id
           :user-username
           :user-password
           :user-email
           :user-google-id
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
              :documentation "GoogleユーザーID（OAuth認証用）"))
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
