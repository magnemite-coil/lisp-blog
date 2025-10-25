(in-package :cl-user)
(defpackage lisp-blog.service.oauth
  (:use :cl)
  (:import-from :lisp-blog.model.user
                :user
                :user-id
                :user-username
                :user-email
                :user-google-id)
  (:import-from :lisp-blog.util.oauth
                :exchange-code-for-token
                :get-google-user-info)
  (:import-from :lisp-blog.middleware.session
                :create-session)
  (:import-from :mito
                :find-dao
                :create-dao
                :save-dao)
  (:import-from :jonathan
                :to-json)
  (:export :process-google-callback))
(in-package :lisp-blog.service.oauth)

;;; OAuth認証サービス
;;;
;;; このモジュールは、Google OAuth認証のビジネスロジックを実装します。
;;; - 認証コールバックの処理
;;; - 既存ユーザー検索または新規ユーザー作成
;;; - セッション作成

(defun find-user-by-google-id (google-id)
  "GoogleユーザーIDでユーザーを検索する

   引数:
     google-id - GoogleユーザーID（文字列）

   戻り値:
     見つかった場合はuserオブジェクト、見つからない場合はnil"
  (mito:find-dao 'user :google-id google-id))

(defun find-user-by-email (email)
  "メールアドレスでユーザーを検索する

   引数:
     email - メールアドレス（文字列）

   戻り値:
     見つかった場合はuserオブジェクト、見つからない場合はnil"
  (mito:find-dao 'user :email email))

(defun generate-username-from-email (email)
  "メールアドレスからユーザー名を生成する

   例: \"user@example.com\" → \"user\"

   引数:
     email - メールアドレス（文字列）

   戻り値:
     ユーザー名（文字列）"
  (let ((at-pos (position #\@ email)))
    (if at-pos
        (subseq email 0 at-pos)
        email)))

(defun ensure-unique-username (base-username)
  "一意のユーザー名を確保する（既に存在する場合は数字を付加）

   例: \"user\" → \"user\" （存在しない場合）
       \"user\" → \"user2\" （\"user\"が存在する場合）

   引数:
     base-username - ベースとなるユーザー名（文字列）

   戻り値:
     一意のユーザー名（文字列）"
  (let ((username base-username)
        (counter 2))
    (loop while (mito:find-dao 'user :username username)
          do (setf username (format nil "~A~D" base-username counter))
             (incf counter))
    username))

(defun create-user-from-google-info (google-user-info)
  "Googleのユーザー情報から新規ユーザーを作成する

   引数:
     google-user-info - Googleから取得したユーザー情報（ハッシュテーブル）

   戻り値:
     作成されたuserオブジェクト"
  (let* ((google-id (gethash "id" google-user-info))
         (email (gethash "email" google-user-info))
         (name (gethash "name" google-user-info))
         (base-username (or name (generate-username-from-email email)))
         (username (ensure-unique-username base-username)))
    (mito:create-dao 'user
                     :username username
                     :email email
                     :google-id google-id
                     :password nil)))  ; OAuth認証なのでパスワードはnil

(defun process-google-callback (code)
  "Google OAuth認証のコールバックを処理する

   処理フロー:
   1. 認証コードをアクセストークンに交換
   2. アクセストークンでGoogleからユーザー情報を取得
   3. GoogleユーザーIDで既存ユーザーを検索
      - 見つかった場合: そのユーザーでログイン
      - 見つからない場合: 新規ユーザーを作成してログイン
   4. セッションを作成
   5. ユーザー情報とセッションIDを返す

   引数:
     code - Googleから返された認証コード（文字列）

   戻り値:
     (user-object . session-id) のコンスセル

   エラー:
     HTTP通信エラー、データベースエラー、またはJSON解析エラーが発生する可能性があります"
  ;; 1. 認証コードをアクセストークンに交換
  (let* ((token-response (exchange-code-for-token code))
         (access-token (gethash "access_token" token-response)))

    ;; 2. アクセストークンでGoogleからユーザー情報を取得
    (let* ((user-info (get-google-user-info access-token))
           (google-id (gethash "id" user-info))
           (email (gethash "email" user-info)))

      ;; 3. GoogleユーザーIDで既存ユーザーを検索
      (let ((user (or (find-user-by-google-id google-id)
                      ;; GoogleユーザーIDで見つからない場合、メールアドレスで検索
                      (let ((existing-user (find-user-by-email email)))
                        (if existing-user
                            ;; 既存ユーザーにGoogleユーザーIDを紐付け
                            (progn
                              (setf (user-google-id existing-user) google-id)
                              (mito:save-dao existing-user)
                              existing-user)
                            ;; 新規ユーザーを作成
                            (create-user-from-google-info user-info))))))

        ;; 4. セッションを作成
        (let ((session-id (create-session (user-id user))))

          ;; 5. ユーザー情報とセッションIDを返す
          (cons user session-id))))))
