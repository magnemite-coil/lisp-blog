(in-package :cl-user)
(defpackage lisp-blog.handler.avatar
  (:use :cl :caveman2)
  (:import-from :lisp-blog.service.avatar
                :upload-avatar
                :delete-avatar)
  (:import-from :lisp-blog.middleware.session
                :get-session-user-id)
  (:import-from :lisp-blog.util.json
                :json-success
                :json-error
                :json-error-with-code)
  (:import-from :lisp-blog.util.error
                :log-error)
  (:import-from :lisp-blog.util.conditions
                :validation-error)
  (:import-from :lack.request
                :request-body-parameters)
  (:export :upload-avatar-handler
           :delete-avatar-handler))
(in-package :lisp-blog.handler.avatar)

;;; ヘルパー関数

(defun get-uploaded-file (params)
  "リクエストパラメータからアップロードされたファイルを取得

   引数:
     params - リクエストボディパラメータ（multipart/form-data）

   戻り値:
     (values content-type size data) または NIL（ファイル未送信）

   パラメータ構造:
     params = ((\"avatar\" . file-hash))
     file-hash = ハッシュテーブル
       :filename => \"image.jpg\"
       :content-type => \"image/jpeg\"
       :size => 12345
       :content => #(バイト配列)"
  (let ((file-param (assoc "avatar" params :test #'string=)))
    (when file-param
      (let ((file (cdr file-param)))
        (when (hash-table-p file)
          (let ((content-type (gethash :content-type file))
                (size (gethash :size file))
                (content (gethash :content file)))
            (when (and content-type size content)
              (values content-type size content))))))))

;;; ハンドラー

(defun upload-avatar-handler ()
  "POST /api/user/avatar - アバター画像アップロード

   リクエスト:
     Content-Type: multipart/form-data
     Cookie: session_id=xxxx, csrf_token=yyyy
     Header: X-CSRF-Token: yyyy
     Body: avatar=<file>

   レスポンス（成功）:
     {
       \"success\": true,
       \"data\": {
         \"avatar_url\": \"https://...?X-Amz-Signature=...\",
         \"message\": \"Avatar uploaded successfully\"
       }
     }

   レスポンス（失敗）:
     {
       \"success\": false,
       \"error\": {
         \"code\": \"VALIDATION_ERROR\",
         \"message\": \"File size exceeds...\"
       }
     }

   エラーコード:
     - UNAUTHORIZED: ログインしていない
     - MISSING_FILE: ファイルが送信されていない
     - VALIDATION_ERROR: ファイルバリデーション失敗
     - UPLOAD_FAILED: S3アップロード失敗

   セキュリティ:
     - CSRFミドルウェアでトークン検証済み
     - Request Size Limitミドルウェアでサイズ制限済み（Layer 1）
     - サービス層で実データサイズ検証（Layer 2）
     - セッション検証でログインユーザーのみ許可"
  (handler-case
      (progn
        ;; セッション検証（認証）
        (let ((user-id (get-session-user-id)))
          (unless user-id
            (return-from upload-avatar-handler
              (multiple-value-bind (json status headers)
                  (json-error-with-code "UNAUTHORIZED" "Login required" :status 401)
                (list status headers (list json)))))

          ;; リクエストボディパラメータ取得（multipart/form-data）
          (let ((params (lack.request:request-body-parameters *request*)))
            ;; ファイル取得
            (multiple-value-bind (content-type size data)
                (get-uploaded-file params)
              (unless (and content-type size data)
                (return-from upload-avatar-handler
                  (multiple-value-bind (json status headers)
                      (json-error-with-code "MISSING_FILE" "Avatar file is required" :status 400)
                    (list status headers (list json)))))

              ;; アバターアップロード（サービス層呼び出し）
              (let ((avatar-url (upload-avatar user-id content-type size data)))
                ;; 成功レスポンス
                (multiple-value-bind (json status headers)
                    (json-success (list :|avatar_url| avatar-url
                                       :|message| "Avatar uploaded successfully")
                                 :status 200)
                  (list status headers (list json))))))))

    ;; バリデーションエラー
    (validation-error (e)
      (let ((error-id (log-error e :handler-name "upload-avatar-handler")))
        (multiple-value-bind (json status headers)
            (json-error-with-code "VALIDATION_ERROR"
                                 (format nil "~A" e)
                                 :status 400
                                 :error-id error-id)
          (list status headers (list json)))))

    ;; その他のエラー（S3アップロード失敗等）
    (error (e)
      (format t "Error uploading avatar: ~A~%" e)
      (let ((error-id (log-error e :handler-name "upload-avatar-handler")))
        (multiple-value-bind (json status headers)
            (json-error-with-code "UPLOAD_FAILED"
                                 "Failed to upload avatar. Please try again."
                                 :status 500
                                 :error-id error-id)
          (list status headers (list json)))))))

(defun delete-avatar-handler ()
  "DELETE /api/user/avatar - アバター画像削除

   リクエスト:
     Cookie: session_id=xxxx, csrf_token=yyyy
     Header: X-CSRF-Token: yyyy

   レスポンス（成功）:
     {
       \"success\": true,
       \"data\": {
         \"message\": \"Avatar deleted successfully\"
       }
     }

   レスポンス（失敗 - アバター未設定）:
     {
       \"success\": false,
       \"error\": {
         \"code\": \"NO_AVATAR\",
         \"message\": \"No avatar to delete\"
       }
     }

   レスポンス（失敗 - その他）:
     {
       \"success\": false,
       \"error\": {
         \"code\": \"DELETE_FAILED\",
         \"message\": \"Failed to delete avatar...\"
       }
     }

   エラーコード:
     - UNAUTHORIZED: ログインしていない
     - NO_AVATAR: アバター未設定
     - DELETE_FAILED: S3削除失敗

   セキュリティ:
     - CSRFミドルウェアでトークン検証済み
     - セッション検証でログインユーザーのみ許可"
  (handler-case
      (progn
        ;; セッション検証（認証）
        (let ((user-id (get-session-user-id)))
          (unless user-id
            (return-from delete-avatar-handler
              (multiple-value-bind (json status headers)
                  (json-error-with-code "UNAUTHORIZED" "Login required" :status 401)
                (list status headers (list json)))))

          ;; アバター削除（サービス層呼び出し）
          (let ((deleted (delete-avatar user-id)))
            (if deleted
                ;; 成功レスポンス
                (multiple-value-bind (json status headers)
                    (json-success (list :|message| "Avatar deleted successfully")
                                 :status 200)
                  (list status headers (list json)))
                ;; アバター未設定
                (multiple-value-bind (json status headers)
                    (json-error-with-code "NO_AVATAR"
                                         "No avatar to delete"
                                         :status 404)
                  (list status headers (list json)))))))

    ;; その他のエラー（S3削除失敗等）
    (error (e)
      (format t "Error deleting avatar: ~A~%" e)
      (let ((error-id (log-error e :handler-name "delete-avatar-handler")))
        (multiple-value-bind (json status headers)
            (json-error-with-code "DELETE_FAILED"
                                 "Failed to delete avatar. Please try again."
                                 :status 500
                                 :error-id error-id)
          (list status headers (list json)))))))
