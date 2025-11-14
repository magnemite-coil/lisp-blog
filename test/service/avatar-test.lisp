(in-package :lisp-blog-test)

;;; アバターサービスのテストスイート

(deftest avatar-service-tests
  (testing "validate-avatar-file - 有効なJPEG"
    (let ((jpeg-data (make-array 2048 :element-type '(unsigned-byte 8) :initial-element 0)))
      ;; JPEGマジックバイト: FF D8 FF
      (setf (aref jpeg-data 0) #xFF)
      (setf (aref jpeg-data 1) #xD8)
      (setf (aref jpeg-data 2) #xFF)
      (ok (lisp-blog.service.avatar::validate-avatar-file "image/jpeg" 2048 jpeg-data))))

  (testing "validate-avatar-file - 有効なPNG"
    (let ((png-data (make-array 2048 :element-type '(unsigned-byte 8) :initial-element 0)))
      ;; PNGマジックバイト: 89 50 4E 47
      (setf (aref png-data 0) #x89)
      (setf (aref png-data 1) #x50)
      (setf (aref png-data 2) #x4E)
      (setf (aref png-data 3) #x47)
      (ok (lisp-blog.service.avatar::validate-avatar-file "image/png" 2048 png-data))))

  (testing "validate-avatar-file - サイズ超過エラー"
    (let ((large-data (make-array (* 6 1024 1024) :element-type '(unsigned-byte 8) :initial-element 0)))
      ;; JPEGマジックバイトを設定
      (setf (aref large-data 0) #xFF)
      (setf (aref large-data 1) #xD8)
      (setf (aref large-data 2) #xFF)
      (ok (signals (lisp-blog.service.avatar::validate-avatar-file
                    "image/jpeg"
                    (* 6 1024 1024)
                    large-data)
                   'lisp-blog.util.conditions:validation-error))))

  (testing "validate-avatar-file - 無効なContent-Type"
    (let ((data (make-array 2048 :element-type '(unsigned-byte 8) :initial-element 0)))
      (ok (signals (lisp-blog.service.avatar::validate-avatar-file
                    "application/pdf"
                    2048
                    data)
                   'lisp-blog.util.conditions:validation-error))))

  (testing "validate-avatar-file - マジックバイト不一致（ファイルタイプ偽装）"
    ;; PNGのマジックバイトだが、Content-TypeはJPEG（偽装）
    (let ((fake-jpeg (make-array 2048 :element-type '(unsigned-byte 8) :initial-element 0)))
      (setf (aref fake-jpeg 0) #x89)  ; PNGのマジックバイト
      (setf (aref fake-jpeg 1) #x50)
      (setf (aref fake-jpeg 2) #x4E)
      (setf (aref fake-jpeg 3) #x47)
      (ok (signals (lisp-blog.service.avatar::validate-avatar-file
                    "image/jpeg"
                    2048
                    fake-jpeg)
                   'lisp-blog.util.conditions:validation-error))))

  (testing "validate-avatar-file - JPEGのマジックバイト検証（正しいパターン）"
    (let ((jpeg-data (make-array 2048 :element-type '(unsigned-byte 8) :initial-element 0)))
      ;; 正しいJPEGマジックバイト: FF D8 FF
      (setf (aref jpeg-data 0) #xFF)
      (setf (aref jpeg-data 1) #xD8)
      (setf (aref jpeg-data 2) #xFF)
      (ok (lisp-blog.service.avatar::validate-avatar-file "image/jpeg" 2048 jpeg-data))))

  (testing "validate-avatar-file - JPEGのマジックバイト検証（不正なパターン）"
    (let ((invalid-jpeg (make-array 2048 :element-type '(unsigned-byte 8) :initial-element 0)))
      ;; 不正なJPEGマジックバイト: FF D8 00 (正しくは FF D8 FF)
      (setf (aref invalid-jpeg 0) #xFF)
      (setf (aref invalid-jpeg 1) #xD8)
      (setf (aref invalid-jpeg 2) #x00)
      (ok (signals (lisp-blog.service.avatar::validate-avatar-file
                    "image/jpeg"
                    2048
                    invalid-jpeg)
                   'lisp-blog.util.conditions:validation-error))))

  (testing "generate-avatar-s3-key - 有効なS3キーを生成"
    (let ((s3-key (lisp-blog.service.avatar::generate-avatar-s3-key 123 "jpg")))
      ;; フォーマット: avatar/123/YYYY-MM-DD-{uuid}.jpg
      (ok (cl-ppcre:scan "^avatar/123/\\d{4}-\\d{2}-\\d{2}-[a-f0-9]{32}\\.jpg$" s3-key))))

  (testing "generate-avatar-s3-key - 異なるユーザーIDで異なるキー"
    (let ((key1 (lisp-blog.service.avatar::generate-avatar-s3-key 123 "jpg"))
          (key2 (lisp-blog.service.avatar::generate-avatar-s3-key 456 "jpg")))
      ;; ユーザーIDが異なれば、パスも異なる
      (ok (not (string= key1 key2)))
      ;; パスにユーザーIDが含まれる
      (ok (cl-ppcre:scan "avatar/123/" key1))
      (ok (cl-ppcre:scan "avatar/456/" key2))))

  (testing "generate-avatar-s3-key - 異なる拡張子で異なるキー"
    (let ((key-jpg (lisp-blog.service.avatar::generate-avatar-s3-key 123 "jpg"))
          (key-png (lisp-blog.service.avatar::generate-avatar-s3-key 123 "png")))
      ;; 拡張子が異なる
      (ok (cl-ppcre:scan "\\.jpg$" key-jpg))
      (ok (cl-ppcre:scan "\\.png$" key-png))))

  (testing "generate-avatar-s3-key - ユニーク性の検証"
    (let ((keys (loop repeat 10
                      collect (lisp-blog.service.avatar::generate-avatar-s3-key 123 "jpg"))))
      ;; 同じユーザーIDでも異なるキーが生成される（UUIDのおかげ）
      (ok (= 10 (length (remove-duplicates keys :test #'string=))))))

  (testing "get-avatar-presigned-url - nilキーでnilを返す"
    (let ((url (lisp-blog.service.avatar:get-avatar-presigned-url nil)))
      (ok (null url))))

  (testing "get-avatar-presigned-url - 空文字列キーでnilを返す"
    (let ((url (lisp-blog.service.avatar:get-avatar-presigned-url "")))
      (ok (null url))))

  (testing "get-avatar-presigned-url - 有効なキーで署名付きURLを返す（環境変数必須）"
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (let ((url (lisp-blog.service.avatar:get-avatar-presigned-url "avatar/123/test.jpg")))
            (ok (stringp url))
            (ok (> (length url) 0))
            (ok (cl-ppcre:scan "^https://" url))
            (ok (cl-ppcre:scan "X-Amz-Signature=" url)))
        (skip "AWS credentials not configured")))))
