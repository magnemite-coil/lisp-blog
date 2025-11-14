(in-package :lisp-blog-test)

;;; AWS S3 署名付きURL生成のテストスイート

(deftest aws-s3-tests
  (testing "generate-presigned-get-url - 署名付きGET URLの形式チェック"
    ;; 環境変数が設定されている場合のみテスト実行
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (let ((url (lisp-blog.util.aws-s3:generate-presigned-get-url "test/avatar.jpg")))
            ;; URLの基本形式をチェック
            (ok (stringp url))
            (ok (> (length url) 0))
            ;; HTTPSで始まる
            (ok (cl-ppcre:scan "^https://" url))
            ;; S3バケット名を含む
            (ok (cl-ppcre:scan (cl-ppcre:quote-meta-chars bucket) url))
            ;; 署名パラメータを含む
            (ok (cl-ppcre:scan "X-Amz-Algorithm=" url))
            (ok (cl-ppcre:scan "X-Amz-Credential=" url))
            (ok (cl-ppcre:scan "X-Amz-Date=" url))
            (ok (cl-ppcre:scan "X-Amz-Expires=" url))
            (ok (cl-ppcre:scan "X-Amz-Signature=" url))
            (ok (cl-ppcre:scan "X-Amz-SignedHeaders=" url)))
        (skip "AWS credentials not configured (set AWS_ACCESS_KEY_ID, AWS_SECRET_ACCESS_KEY, AWS_REGION, S3_AVATAR_BUCKET)"))))

  (testing "generate-presigned-get-url - デフォルトの有効期限（900秒）"
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (let ((url (lisp-blog.util.aws-s3:generate-presigned-get-url "test/avatar.jpg")))
            ;; X-Amz-Expires=900 を含むはず
            (ok (cl-ppcre:scan "X-Amz-Expires=900" url)))
        (skip "AWS credentials not configured"))))

  (testing "generate-presigned-get-url - カスタム有効期限"
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (let ((url (lisp-blog.util.aws-s3:generate-presigned-get-url "test/avatar.jpg" :expiration 3600)))
            ;; X-Amz-Expires=3600 を含むはず
            (ok (cl-ppcre:scan "X-Amz-Expires=3600" url)))
        (skip "AWS credentials not configured"))))

  (testing "generate-presigned-put-url - 署名付きPUT URLの形式チェック"
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (let ((url (lisp-blog.util.aws-s3:generate-presigned-put-url "test/avatar.jpg" "image/jpeg")))
            ;; URLの基本形式をチェック
            (ok (stringp url))
            (ok (> (length url) 0))
            ;; HTTPSで始まる
            (ok (cl-ppcre:scan "^https://" url))
            ;; S3バケット名を含む
            (ok (cl-ppcre:scan (cl-ppcre:quote-meta-chars bucket) url))
            ;; 署名パラメータを含む
            (ok (cl-ppcre:scan "X-Amz-Algorithm=" url))
            (ok (cl-ppcre:scan "X-Amz-Credential=" url))
            (ok (cl-ppcre:scan "X-Amz-Date=" url))
            (ok (cl-ppcre:scan "X-Amz-Expires=" url))
            (ok (cl-ppcre:scan "X-Amz-Signature=" url))
            (ok (cl-ppcre:scan "X-Amz-SignedHeaders=" url))
            ;; Content-Typeヘッダーを含む
            (ok (cl-ppcre:scan "content-type" url)))
        (skip "AWS credentials not configured"))))

  (testing "generate-presigned-get-url - S3キーのパスエンコーディング"
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (progn
            ;; スペースを含むキー
            (let ((url (lisp-blog.util.aws-s3:generate-presigned-get-url "test/avatar with spaces.jpg")))
              (ok (stringp url))
              ;; スペースは%20にエンコードされる
              (ok (cl-ppcre:scan "%20" url)))

            ;; 特殊文字を含むキー
            (let ((url (lisp-blog.util.aws-s3:generate-presigned-get-url "test/avatar+special.jpg")))
              (ok (stringp url))
              ;; +は%2Bにエンコードされる
              (ok (cl-ppcre:scan "%2B" url))))
        (skip "AWS credentials not configured"))))

  (testing "generate-presigned-get-url - 異なるキーで異なるURLを生成"
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (let ((url1 (lisp-blog.util.aws-s3:generate-presigned-get-url "avatar/user1/image.jpg"))
                (url2 (lisp-blog.util.aws-s3:generate-presigned-get-url "avatar/user2/image.jpg")))
            ;; 異なるキーで異なるURLが生成される
            (ok (not (string= url1 url2))))
        (skip "AWS credentials not configured"))))

  (testing "generate-presigned-put-url - 異なるContent-Typeで異なるURLを生成"
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (let ((url1 (lisp-blog.util.aws-s3:generate-presigned-put-url "test/avatar.jpg" "image/jpeg"))
                (url2 (lisp-blog.util.aws-s3:generate-presigned-put-url "test/avatar.png" "image/png")))
            ;; 異なるContent-Typeで異なるURLが生成される
            (ok (not (string= url1 url2))))
        (skip "AWS credentials not configured"))))

  (testing "generate-presigned-get-url - nilキーでエラー"
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (progn
            ;; nilキーの場合、nilを返す（エラーではなく）
            (let ((url (lisp-blog.util.aws-s3:generate-presigned-get-url nil)))
              (ok (null url))))
        (skip "AWS credentials not configured"))))

  (testing "generate-presigned-get-url - 空文字列キーでエラー"
    (let ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
          (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
          (region (uiop:getenv "AWS_REGION"))
          (bucket (uiop:getenv "S3_AVATAR_BUCKET")))
      (if (and access-key secret-key region bucket)
          (progn
            ;; 空文字列キーの場合、nilを返す（エラーではなく）
            (let ((url (lisp-blog.util.aws-s3:generate-presigned-get-url "")))
              (ok (null url))))
        (skip "AWS credentials not configured")))))
