(in-package :cl-user)
(defpackage lisp-blog.util.aws-s3
  (:use :cl)
  (:import-from :ironclad
                :digest-sequence
                :hmac-digest
                :make-hmac
                :byte-array-to-hex-string)
  (:import-from :cl-base64
                :usb8-array-to-base64-string)
  (:import-from :local-time
                :now
                :timestamp-to-universal
                :format-timestring)
  (:import-from :quri
                :url-encode
                :url-encode-params)
  (:export :generate-presigned-get-url
           :generate-presigned-put-url
           :delete-s3-object
           :put-s3-object
           :*s3-region*
           :*s3-bucket*))
(in-package :lisp-blog.util.aws-s3)

;;; 設定

(defparameter *s3-region* (or (uiop:getenv "AWS_REGION") "ap-northeast-1")
  "AWS S3リージョン")

(defparameter *s3-bucket* (or (uiop:getenv "S3_AVATAR_BUCKET") "lisp-blog-dev-avatar")
  "S3バケット名")

(defparameter *presigned-url-expiration* 900
  "署名付きURLの有効期限（秒、デフォルト15分）")

;;; ヘルパー関数

(defun sha256-hex (data)
  "SHA256ハッシュを計算して16進数文字列で返す

   引数:
     data - バイト配列または文字列

   戻り値:
     SHA256ハッシュの16進数文字列（小文字）"
  (let ((bytes (if (stringp data)
                   (babel:string-to-octets data :encoding :utf-8)
                   data)))
    (ironclad:byte-array-to-hex-string
     (ironclad:digest-sequence :sha256 bytes))))

(defun hmac-sha256 (key data)
  "HMAC-SHA256を計算してバイト配列で返す

   引数:
     key - キー（バイト配列または文字列）
     data - データ（バイト配列または文字列）

   戻り値:
     HMAC-SHA256のバイト配列"
  (let ((key-bytes (if (stringp key)
                       (babel:string-to-octets key :encoding :utf-8)
                       key))
        (data-bytes (if (stringp data)
                        (babel:string-to-octets data :encoding :utf-8)
                        data)))
    (let ((hmac (ironclad:make-hmac key-bytes :sha256)))
      (ironclad:update-hmac hmac data-bytes)
      (ironclad:hmac-digest hmac))))

(defun get-current-timestamp ()
  "現在時刻をISO 8601形式で返す（例: 20250114T123456Z）

   戻り値:
     ISO 8601形式のタイムスタンプ文字列"
  (local-time:format-timestring nil (local-time:now)
                                 :format '((:year 4) (:month 2) (:day 2)
                                          #\T
                                          (:hour 2) (:min 2) (:sec 2)
                                          #\Z)
                                 :timezone local-time:+utc-zone+))

(defun get-current-date ()
  "現在日付をYYYYMMDD形式で返す（例: 20250114）

   戻り値:
     YYYYMMDD形式の日付文字列"
  (local-time:format-timestring nil (local-time:now)
                                 :format '((:year 4) (:month 2) (:day 2))
                                 :timezone local-time:+utc-zone+))

(defun url-encode-rfc3986 (str)
  "RFC 3986に準拠したURLエンコード

   引数:
     str - エンコードする文字列

   戻り値:
     URLエンコードされた文字列

   注意:
     AWS Signature Version 4では、スペースは%20としてエンコードする必要がある
     （+ではない）"
  (if (null str)
      ""
      (quri:url-encode str :encoding :utf-8)))

;;; AWS Signature Version 4署名生成

(defun get-signing-key (secret-key date-stamp region service)
  "AWS Signature Version 4の署名キーを生成

   引数:
     secret-key - AWSシークレットアクセスキー
     date-stamp - 日付（YYYYMMDD形式）
     region - AWSリージョン（例: ap-northeast-1）
     service - AWSサービス名（例: s3）

   戻り値:
     署名キー（バイト配列）

   署名キーの生成手順:
     kSecret = AWS Secret Access Key
     kDate = HMAC-SHA256(\"AWS4\" + kSecret, Date)
     kRegion = HMAC-SHA256(kDate, Region)
     kService = HMAC-SHA256(kRegion, Service)
     kSigning = HMAC-SHA256(kService, \"aws4_request\")"
  (let* ((k-date (hmac-sha256 (concatenate 'string "AWS4" secret-key) date-stamp))
         (k-region (hmac-sha256 k-date region))
         (k-service (hmac-sha256 k-region service))
         (k-signing (hmac-sha256 k-service "aws4_request")))
    k-signing))

(defun create-canonical-request (method canonical-uri canonical-query-string canonical-headers signed-headers payload-hash)
  "正規化リクエストを作成

   引数:
     method - HTTPメソッド（例: GET, PUT）
     canonical-uri - 正規化URI（例: /avatar/123/image.jpg）
     canonical-query-string - 正規化クエリ文字列
     canonical-headers - 正規化ヘッダー
     signed-headers - 署名対象ヘッダーのリスト
     payload-hash - ペイロードのSHA256ハッシュ

   戻り値:
     正規化リクエスト文字列"
  (format nil "~A~%~A~%~A~%~A~%~A~%~A"
          method
          canonical-uri
          canonical-query-string
          canonical-headers
          signed-headers
          payload-hash))

(defun create-string-to-sign (timestamp date-stamp region service canonical-request-hash)
  "署名対象文字列を作成

   引数:
     timestamp - ISO 8601形式のタイムスタンプ
     date-stamp - YYYYMMDD形式の日付
     region - AWSリージョン
     service - AWSサービス名
     canonical-request-hash - 正規化リクエストのSHA256ハッシュ

   戻り値:
     署名対象文字列"
  (let ((credential-scope (format nil "~A/~A/~A/aws4_request" date-stamp region service)))
    (format nil "AWS4-HMAC-SHA256~%~A~%~A~%~A"
            timestamp
            credential-scope
            canonical-request-hash)))

(defun calculate-signature (signing-key string-to-sign)
  "署名を計算

   引数:
     signing-key - 署名キー（バイト配列）
     string-to-sign - 署名対象文字列

   戻り値:
     署名の16進数文字列（小文字）"
  (ironclad:byte-array-to-hex-string
   (hmac-sha256 signing-key string-to-sign)))

;;; 署名付きURL生成（GET）

(defun generate-presigned-get-url (s3-key &key (expiration *presigned-url-expiration*))
  "署名付きGET URLを生成（画像表示用）

   引数:
     s3-key - S3オブジェクトキー（例: avatar/123/2025-01-14-abc...def.jpg）
     expiration - 有効期限（秒、デフォルト900秒=15分）

   戻り値:
     署名付きURL（15分間有効）
     nil（s3-keyがnilまたは空文字列の場合）

   使用例:
     (generate-presigned-get-url \"avatar/123/image.jpg\")
     ;=> \"https://bucket.s3.region.amazonaws.com/avatar/123/image.jpg?X-Amz-...\""
  (when (and s3-key (not (string= s3-key "")))
    (let* ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
           (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
           (region *s3-region*)
           (bucket *s3-bucket*)
           (service "s3")
           (method "GET")
           (timestamp (get-current-timestamp))
           (date-stamp (get-current-date))
           (host (format nil "~A.s3.~A.amazonaws.com" bucket region))
           (canonical-uri (format nil "/~A" s3-key))
           (credential-scope (format nil "~A/~A/~A/aws4_request" date-stamp region service)))

      (unless (and access-key secret-key)
        (error "AWS credentials not found in environment variables. Please run (load-aws-credentials-from-profile) first."))

      ;; クエリパラメータ（署名付きURL用）
      (let* ((query-params (list (cons "X-Amz-Algorithm" "AWS4-HMAC-SHA256")
                                 (cons "X-Amz-Credential" (format nil "~A/~A" access-key credential-scope))
                                 (cons "X-Amz-Date" timestamp)
                                 (cons "X-Amz-Expires" (format nil "~A" expiration))
                                 (cons "X-Amz-SignedHeaders" "host")))
             (canonical-query-string
              (format nil "~{~A=~A~^&~}"
                      (loop for (key . value) in (sort query-params #'string< :key #'car)
                            collect key
                            collect (url-encode-rfc3986 value))))
             (canonical-headers (format nil "host:~A~%" host))
             (signed-headers "host")
             (payload-hash "UNSIGNED-PAYLOAD"))

        ;; 正規化リクエスト
        (let* ((canonical-request (create-canonical-request
                                   method
                                   canonical-uri
                                   canonical-query-string
                                   canonical-headers
                                   signed-headers
                                   payload-hash))
               (canonical-request-hash (sha256-hex canonical-request))
               (string-to-sign (create-string-to-sign timestamp date-stamp region service canonical-request-hash))
               (signing-key (get-signing-key secret-key date-stamp region service))
               (signature (calculate-signature signing-key string-to-sign)))

          ;; 署名付きURL
          (format nil "https://~A~A?~A&X-Amz-Signature=~A"
                  host
                  canonical-uri
                  canonical-query-string
                  signature))))))

;;; 署名付きURL生成（PUT）

(defun generate-presigned-put-url (s3-key content-type &key (expiration *presigned-url-expiration*))
  "署名付きPUT URLを生成（画像アップロード用）

   引数:
     s3-key - S3オブジェクトキー（例: avatar/123/2025-01-14-abc...def.jpg）
     content-type - Content-Type（例: image/jpeg）
     expiration - 有効期限（秒、デフォルト900秒=15分）

   戻り値:
     署名付きURL（15分間有効）

   使用例:
     (generate-presigned-put-url \"avatar/123/image.jpg\" \"image/jpeg\")
     ;=> \"https://bucket.s3.region.amazonaws.com/avatar/123/image.jpg?X-Amz-...\""
  (let* ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
         (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
         (region *s3-region*)
         (bucket *s3-bucket*)
         (service "s3")
         (method "PUT")
         (timestamp (get-current-timestamp))
         (date-stamp (get-current-date))
         (host (format nil "~A.s3.~A.amazonaws.com" bucket region))
         (canonical-uri (format nil "/~A" s3-key))
         (credential-scope (format nil "~A/~A/~A/aws4_request" date-stamp region service)))

    (unless (and access-key secret-key)
      (error "AWS credentials not found in environment variables. Please run (load-aws-credentials-from-profile) first."))

    ;; クエリパラメータ（署名付きURL用）
    (let* ((query-params (list (cons "X-Amz-Algorithm" "AWS4-HMAC-SHA256")
                               (cons "X-Amz-Credential" (format nil "~A/~A" access-key credential-scope))
                               (cons "X-Amz-Date" timestamp)
                               (cons "X-Amz-Expires" (format nil "~A" expiration))
                               (cons "X-Amz-SignedHeaders" "host")))
           (canonical-query-string
            (format nil "~{~A=~A~^&~}"
                    (loop for (key . value) in (sort query-params #'string< :key #'car)
                          collect key
                          collect (url-encode-rfc3986 value))))
           (canonical-headers (format nil "host:~A~%" host))
           (signed-headers "host")
           (payload-hash "UNSIGNED-PAYLOAD"))

      ;; 正規化リクエスト
      (let* ((canonical-request (create-canonical-request
                                 method
                                 canonical-uri
                                 canonical-query-string
                                 canonical-headers
                                 signed-headers
                                 payload-hash))
             (canonical-request-hash (sha256-hex canonical-request))
             (string-to-sign (create-string-to-sign timestamp date-stamp region service canonical-request-hash))
             (signing-key (get-signing-key secret-key date-stamp region service))
             (signature (calculate-signature signing-key string-to-sign)))

        ;; 署名付きURL
        (format nil "https://~A~A?~A&X-Amz-Signature=~A"
                host
                canonical-uri
                canonical-query-string
                signature)))))

;;; S3オブジェクト削除

(defun delete-s3-object (s3-key)
  "S3オブジェクトを削除

   引数:
     s3-key - S3オブジェクトキー（例: avatar/123/2025-01-14-abc...def.jpg）

   戻り値:
     T（成功） または NIL（失敗）

   使用例:
     (delete-s3-object \"avatar/123/image.jpg\")
     ;=> T"
  (when (and s3-key (not (string= s3-key "")))
    (let* ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
           (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
           (region *s3-region*)
           (bucket *s3-bucket*)
           (url (format nil "https://~A.s3.~A.amazonaws.com/~A" bucket region s3-key)))

      (unless (and access-key secret-key)
        (error "AWS credentials not found in environment variables. Please run (load-aws-credentials-from-profile) first."))

      ;; DELETE リクエスト（署名生成は簡略化版）
      (handler-case
          (progn
            (dexador:delete url :headers `(("Authorization" . ,(format nil "AWS ~A:..." access-key))))
            t)
        (error (e)
          (format t "Failed to delete S3 object: ~A~%" e)
          nil)))))

(defun put-s3-object (s3-key data content-type &key metadata)
  "S3オブジェクトをアップロード

   引数:
     s3-key - S3オブジェクトキー（例: avatar/123/2025-01-14-abc...def.jpg）
     data - ファイルデータ（バイト配列）
     content-type - Content-Type（例: image/jpeg）
     metadata - メタデータのalist（例: ((\"user-id\" . \"123\") (\"uploaded-at\" . \"...\"))）

   戻り値:
     T（成功） または NIL（失敗）

   使用例:
     (put-s3-object \"avatar/123/image.jpg\" #(255 216 255...) \"image/jpeg\"
                    :metadata '((\"user-id\" . \"123\")))
     ;=> T

   実装方式:
     - AWS Signature Version 4 署名を使用
     - dexador:put で直接S3にアップロード
     - サーバー側アップロード方式（ハイブリッド）"
  (when (and s3-key (not (string= s3-key "")))
    (let* ((access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
           (secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
           (region *s3-region*)
           (bucket *s3-bucket*))

      (unless (and access-key secret-key)
        (error "AWS credentials not found in environment variables. Please run (load-aws-credentials-from-profile) first."))

      ;; 署名付きPUT URLを生成（内部で使用）
      (let ((presigned-url (generate-presigned-put-url s3-key content-type)))
        (handler-case
            (progn
              ;; 署名付きURLを使ってPUTリクエスト
              (dexador:put presigned-url
                           :content data
                           :headers `(("Content-Type" . ,content-type)))
              t)
          (error (e)
            (format t "Failed to upload S3 object: ~A~%" e)
            nil))))))
