(in-package :cl-user)
(defpackage lisp-blog.service.avatar
  (:use :cl)
  (:import-from :lisp-blog.model.user
                :user
                :user-id
                :user-avatar-s3-key
                :user-avatar-updated-at)
  (:import-from :lisp-blog.util.aws-s3
                :s3-put-object
                :s3-delete-object
                :s3-generate-presigned-url)
  (:import-from :lisp-blog.util.conditions
                :validation-error)
  (:import-from :mito
                :find-dao
                :save-dao)
  (:import-from :ironclad
                :make-random-salt
                :byte-array-to-hex-string)
  (:import-from :local-time
                :now
                :format-timestring)
  (:export :upload-avatar
           :delete-avatar
           :get-avatar-presigned-url))
(in-package :lisp-blog.service.avatar)

;;; 定数

(defparameter *max-avatar-size* (* 5 1024 1024)
  "アバター画像の最大サイズ（5MB）")

(defparameter *allowed-content-types*
  '("image/jpeg" "image/png")
  "許可されるContent-Type")

(defparameter *magic-bytes*
  '(("image/jpeg" . #(#xFF #xD8 #xFF))
    ("image/png"  . #(#x89 #x50 #x4E #x47)))
  "ファイルタイプのマジックバイト（ファイルタイプ偽装検出用）")

(defparameter *presigned-url-expires* 900
  "署名付きURLの有効期限（秒）: 15分")

;;; ヘルパー関数

(defun get-file-extension (content-type)
  "Content-Typeからファイル拡張子を取得

   引数:
     content-type - Content-Type文字列（例: 'image/jpeg'）

   戻り値:
     ファイル拡張子（例: 'jpg'）"
  (cond
    ((string= content-type "image/jpeg") "jpg")
    ((string= content-type "image/png") "png")
    (t "bin")))

(defun check-magic-bytes (content-type data)
  "マジックバイトを検証してファイルタイプ偽装を検出

   引数:
     content-type - 宣言されたContent-Type
     data - ファイルデータ（バイト配列）

   戻り値:
     T（検証OK） または NIL（マジックバイト不一致）

   セキュリティ:
     攻撃者がPNGファイルの拡張子を.jpgに変えてアップロードしても、
     マジックバイトをチェックすることで偽装を検出できます。

   例:
     ;; JPEGのマジックバイト: FF D8 FF
     (check-magic-bytes 'image/jpeg' #(#xFF #xD8 #xFF ...)) ;=> T
     ;; PNGのマジックバイトだがJPEGを宣言（偽装）
     (check-magic-bytes 'image/jpeg' #(#x89 #x50 #x4E #x47 ...)) ;=> NIL"
  (let ((expected-magic (cdr (assoc content-type *magic-bytes* :test #'string=))))
    (when expected-magic
      (and (>= (length data) (length expected-magic))
           (every #'= expected-magic (subseq data 0 (length expected-magic)))))))

(defun validate-avatar-file (content-type size data)
  "アバターファイルをバリデーション（Layer 2: 実データ検証）

   引数:
     content-type - Content-Type文字列
     size - ファイルサイズ（バイト）
     data - ファイルデータ（バイト配列）

   エラー:
     validation-error - バリデーション失敗時

   バリデーション項目:
     1. ファイルサイズ（5MB以下）
     2. Content-Type（JPEG/PNGのみ）
     3. マジックバイト（ファイルタイプ偽装検出）

   セキュリティ:
     - Layer 1（ミドルウェア）: Content-Lengthヘッダーをチェック
     - Layer 2（この関数）: 実データサイズとマジックバイトをチェック
     - 2層防御により、Content-Length偽装攻撃を防ぐ"
  ;; サイズチェック
  (when (> size *max-avatar-size*)
    (error 'validation-error
           :message (format nil "Avatar file size must be ~A bytes or less (actual: ~A bytes)"
                           *max-avatar-size* size)))

  ;; Content-Typeチェック
  (unless (member content-type *allowed-content-types* :test #'string=)
    (error 'validation-error
           :message (format nil "Invalid content type: ~A (allowed: ~{~A~^, ~})"
                           content-type *allowed-content-types*)))

  ;; マジックバイトチェック（ファイルタイプ偽装検出）
  (unless (check-magic-bytes content-type data)
    (error 'validation-error
           :message (format nil "File magic bytes do not match content type: ~A" content-type)))

  t)

(defun generate-avatar-s3-key (user-id extension)
  "アバター画像のS3オブジェクトキーを生成

   引数:
     user-id - ユーザーID
     extension - ファイル拡張子（例: 'jpg'）

   戻り値:
     S3オブジェクトキー（例: 'avatar/123/2025-01-14-a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b.jpg'）

   フォーマット:
     avatar/{user_id}/{日付}-{UUID}.{拡張子}

   例:
     (generate-avatar-s3-key 123 'jpg')
     ;=> 'avatar/123/2025-01-14-a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b.jpg'

   セキュリティ:
     - UUIDを使用してファイル名の推測を防止
     - 日付を含めて管理しやすく"
  (let* ((date-str (local-time:format-timestring nil (local-time:now) :format '(:year "-" (:month 2) "-" (:day 2))))
         (uuid (ironclad:byte-array-to-hex-string (ironclad:make-random-salt 16))))
    (format nil "avatar/~A/~A-~A.~A" user-id date-str uuid extension)))

;;; 公開API

(defun upload-avatar (user-id content-type size data)
  "アバター画像をアップロード

   引数:
     user-id - ユーザーID
     content-type - Content-Type文字列（例: 'image/jpeg'）
     size - ファイルサイズ（バイト）
     data - ファイルデータ（バイト配列）

   戻り値:
     署名付きURL（15分間有効）

   エラー:
     validation-error - バリデーション失敗時
     error - S3アップロード失敗、ユーザー不存在等

   処理フロー:
     1. ファイルバリデーション（サイズ、Content-Type、マジックバイト）
     2. S3キー生成
     3. 古いアバターがあればS3から削除
     4. 新しいアバターをS3にアップロード
     5. DBのavatar_s3_keyとavatar_updated_atを更新
     6. 署名付きURL生成して返却

   セキュリティ:
     - 2層防御のバリデーション
     - S3はプライベートバケット（署名付きURLのみアクセス可能）
     - AES-256自動暗号化"
  ;; バリデーション
  (validate-avatar-file content-type size data)

  ;; ユーザー取得
  (let ((user (mito:find-dao 'user :id user-id)))
    (unless user
      (error "User not found: ~A" user-id))

    ;; S3キー生成
    (let* ((extension (get-file-extension content-type))
           (s3-key (generate-avatar-s3-key user-id extension))
           (old-s3-key (user-avatar-s3-key user)))

      ;; 古いアバターをS3から削除
      (when old-s3-key
        (handler-case
            (s3-delete-object old-s3-key)
          (error (e)
            (format t "Warning: Failed to delete old avatar from S3: ~A~%" e))))

      ;; 新しいアバターをS3にアップロード
      (s3-put-object s3-key data content-type
                     :metadata (list (cons "user-id" (format nil "~A" user-id))
                                   (cons "uploaded-at" (format nil "~A" (local-time:now)))))

      ;; DBを更新
      (setf (user-avatar-s3-key user) s3-key)
      (setf (user-avatar-updated-at user) (local-time:now))
      (mito:save-dao user)

      ;; 署名付きURL生成
      (s3-generate-presigned-url s3-key :expires *presigned-url-expires*))))

(defun delete-avatar (user-id)
  "アバター画像を削除

   引数:
     user-id - ユーザーID

   戻り値:
     T（削除成功） または NIL（アバター未設定）

   エラー:
     error - ユーザー不存在、S3削除失敗等

   処理フロー:
     1. ユーザー取得
     2. アバター設定済みかチェック
     3. S3から削除
     4. DBのavatar_s3_keyとavatar_updated_atをクリア"
  (let ((user (mito:find-dao 'user :id user-id)))
    (unless user
      (error "User not found: ~A" user-id))

    (let ((s3-key (user-avatar-s3-key user)))
      (if s3-key
          (progn
            ;; S3から削除
            (s3-delete-object s3-key)

            ;; DBを更新
            (setf (user-avatar-s3-key user) nil)
            (setf (user-avatar-updated-at user) nil)
            (mito:save-dao user)

            t)
          ;; アバター未設定
          nil))))

(defun get-avatar-presigned-url (s3-key)
  "アバター画像の署名付きURLを生成

   引数:
     s3-key - S3オブジェクトキー（例: 'avatar/123/2025-01-14-abc123.jpg'）

   戻り値:
     署名付きURL（15分間有効） または NIL（s3-keyがnil）

   使用例:
     ;; プロフィールレスポンス生成時に使用
     (get-avatar-presigned-url (user-avatar-s3-key user))
     ;=> 'https://bucket.s3.amazonaws.com/avatar/...?X-Amz-Signature=...'

   セキュリティ:
     - 有効期限15分で自動失効
     - URL流出時の被害を最小化"
  (when s3-key
    (s3-generate-presigned-url s3-key :expires *presigned-url-expires*)))
