(in-package :lisp-blog-test)

;;; OAuth ユーティリティのテストスイート

(def-suite oauth-util-tests
  :in lisp-blog-test-suite
  :description "OAuth ユーティリティのテスト")

(in-suite oauth-util-tests)

;;; ヘルパー関数

(defun setup-test-env ()
  "テスト用環境変数を設定"
  (setf (gethash "GOOGLE_CLIENT_ID" lisp-blog.util.env::*env-vars*)
        "test-client-id-123")
  (setf (gethash "GOOGLE_CLIENT_SECRET" lisp-blog.util.env::*env-vars*)
        "test-client-secret-456")
  (setf (gethash "GOOGLE_REDIRECT_URI" lisp-blog.util.env::*env-vars*)
        "http://localhost:8080/api/auth/google/callback"))

(defun clear-test-env ()
  "テスト用環境変数をクリア"
  (remhash "GOOGLE_CLIENT_ID" lisp-blog.util.env::*env-vars*)
  (remhash "GOOGLE_CLIENT_SECRET" lisp-blog.util.env::*env-vars*)
  (remhash "GOOGLE_REDIRECT_URI" lisp-blog.util.env::*env-vars*))

;;; A. generate-oauth-state関数のテスト

(test generate-oauth-state-basic
  "正常系: state生成"
  (let ((state (generate-oauth-state)))
    (is (stringp state))
    (is (>= (length state) 24))))

(test generate-oauth-state-unique
  "正常系: 毎回異なる値を生成"
  (let ((states (loop repeat 10 collect (generate-oauth-state))))
    (is (= 10 (length (remove-duplicates states :test #'string=))))))

(test generate-oauth-state-base64-format
  "正常系: Base64形式の文字列"
  (let ((state (generate-oauth-state)))
    ;; Base64文字列は英数字と+/=のみ
    (is (every (lambda (c)
                 (or (alphanumericp c)
                     (char= c #\+)
                     (char= c #\/)
                     (char= c #\=)))
               state))))

(test generate-oauth-state-entropy
  "セキュリティ: 十分なエントロピー（重複なし）"
  (let ((states (loop repeat 100 collect (generate-oauth-state))))
    (is (= 100 (length (remove-duplicates states :test #'string=))))))

;;; B. make-google-auth-url関数のテスト

(test make-google-auth-url-basic
  "正常系: 正しいURL生成"
  (setup-test-env)
  (unwind-protect
       (let ((url (make-google-auth-url "test-state-123")))
         (is (stringp url))
         (is (search "https://accounts.google.com/o/oauth2/v2/auth" url))
         (is (search "client_id=test-client-id-123" url))
         (is (search "state=test-state-123" url)))
    (clear-test-env)))

(test make-google-auth-url-contains-required-params
  "正常系: 必須パラメータを含む"
  (setup-test-env)
  (unwind-protect
       (let ((url (make-google-auth-url "state")))
         (is (search "response_type=code" url))
         (is (search "scope=" url))
         (is (or (search "scope=openid" url)
                 (search "scope=openid%20" url))))
    (clear-test-env)))

(test make-google-auth-url-redirect-uri
  "正常系: redirect_uriを含む"
  (setup-test-env)
  (unwind-protect
       (let ((url (make-google-auth-url "state")))
         ;; redirect_uriパラメータがエンコードされて含まれていることを確認
         (is (search "redirect_uri=http%3A%2F%2Flocalhost%3A8080%2Fapi%2Fauth%2Fgoogle%2Fcallback" url)))
    (clear-test-env)))

(test make-google-auth-url-with-special-chars
  "エッジケース: 特殊文字を含むstate"
  (setup-test-env)
  (unwind-protect
       (let ((url (make-google-auth-url "state+with/special=chars")))
         (is (stringp url))
         ;; URLエンコードされているはず
         (is (search "state=" url)))
    (clear-test-env)))

(test make-google-auth-url-scopes
  "正常系: scopeパラメータを確認"
  (setup-test-env)
  (unwind-protect
       (let ((url (make-google-auth-url "state")))
         ;; openid, profile, emailのいずれかを含む
         (is (or (search "openid" url)
                 (search "profile" url)
                 (search "email" url))))
    (clear-test-env)))

;;; C. exchange-code-for-token関数のテスト（モック使用）

(test exchange-code-for-token-success
  "正常系: 有効なコードでトークン取得（モック）"
  (setup-test-env)
  (unwind-protect
       (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
         (unwind-protect
              (progn
                ;; safe-postをモック
                (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                      (lambda (url &rest args)
                        (declare (ignore url args))
                        "{\"access_token\": \"mock-access-token-123\", \"token_type\": \"Bearer\", \"expires_in\": 3600}"))
                (let ((result (exchange-code-for-token "valid-code")))
                  (is (not (null result)))
                  (is (string= "mock-access-token-123" (getf result :|access_token|)))))
           ;; クリーンアップ
           (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
    (clear-test-env)))

(test exchange-code-for-token-with-refresh-token
  "正常系: リフレッシュトークンも含む（モック）"
  (setup-test-env)
  (unwind-protect
       (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
         (unwind-protect
              (progn
                (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                      (lambda (url &rest args)
                        (declare (ignore url args))
                        "{\"access_token\": \"token\", \"refresh_token\": \"refresh\", \"expires_in\": 3600}"))
                (let ((result (exchange-code-for-token "code")))
                  (is (string= "token" (getf result :|access_token|)))
                  (is (string= "refresh" (getf result :|refresh_token|)))))
           (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
    (clear-test-env)))

(test exchange-code-for-token-invalid-code
  "異常系: 無効なコード（モック）"
  (setup-test-env)
  (unwind-protect
       (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
         (unwind-protect
              (progn
                (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                      (lambda (url &rest args)
                        (declare (ignore url args))
                        (error 'lisp-blog.util.conditions:validation-error
                               :message "Invalid authorization code")))
                (signals lisp-blog.util.conditions:validation-error
                  (exchange-code-for-token "invalid-code")))
           (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
    (clear-test-env)))

(test exchange-code-for-token-network-error
  "異常系: ネットワークエラー（モック）"
  (setup-test-env)
  (unwind-protect
       (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
         (unwind-protect
              (progn
                (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                      (lambda (url &rest args)
                        (declare (ignore url args))
                        (error 'lisp-blog.util.conditions:system-error
                               :message "Network error")))
                (signals lisp-blog.util.conditions:system-error
                  (exchange-code-for-token "code")))
           (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
    (clear-test-env)))

(test exchange-code-for-token-invalid-json
  "エッジケース: 不正なJSONレスポンス（モック）"
  (setup-test-env)
  (unwind-protect
       (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
         (unwind-protect
              (progn
                (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                      (lambda (url &rest args)
                        (declare (ignore url args))
                        "{invalid json"))
                (signals lisp-blog.util.conditions:system-error
                  (exchange-code-for-token "code")))
           (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
    (clear-test-env)))

(test exchange-code-for-token-empty-response
  "エッジケース: 空レスポンス（モック）"
  (setup-test-env)
  (unwind-protect
       (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
         (unwind-protect
              (progn
                (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                      (lambda (url &rest args)
                        (declare (ignore url args))
                        "{}"))
                ;; 空のJSONオブジェクトはNILを返す（Jonathanの仕様）
                (let ((result (exchange-code-for-token "code")))
                  ;; access_tokenがないことを確認
                  (is (null (getf result :|access_token|)))))
           (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
    (clear-test-env)))

;;; D. get-google-user-info関数のテスト（モック使用）

(test get-google-user-info-success
  "正常系: ユーザー情報取得（モック）"
  (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
    (unwind-protect
         (progn
           (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                 (lambda (url &rest args)
                   (declare (ignore url args))
                   "{\"id\": \"123456789\", \"email\": \"test@example.com\", \"verified_email\": true, \"name\": \"Test User\"}"))
           (let ((result (get-google-user-info "mock-token")))
             (is (not (null result)))
             (is (string= "123456789" (getf result :|id|)))
             (is (string= "test@example.com" (getf result :|email|)))))
      (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

(test get-google-user-info-email-not-verified
  "正常系: メール未確認ユーザー（モック）"
  (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
    (unwind-protect
         (progn
           (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                 (lambda (url &rest args)
                   (declare (ignore url args))
                   "{\"id\": \"123\", \"email\": \"test@example.com\", \"verified_email\": false}"))
           (let ((result (get-google-user-info "token")))
             (is (not (null result)))
             ;; verified_emailがfalseでも情報取得可能
             (is (not (getf result :|verified_email|)))))
      (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

(test get-google-user-info-invalid-token
  "異常系: 無効なトークン（モック）"
  (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
    (unwind-protect
         (progn
           (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                 (lambda (url &rest args)
                   (declare (ignore url args))
                   (error 'lisp-blog.util.conditions:authentication-error
                          :message "Invalid token")))
           (signals lisp-blog.util.conditions:authentication-error
             (get-google-user-info "invalid-token")))
      (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

(test get-google-user-info-expired-token
  "異常系: トークン期限切れ（モック）"
  (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
    (unwind-protect
         (progn
           (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                 (lambda (url &rest args)
                   (declare (ignore url args))
                   (error 'lisp-blog.util.conditions:authentication-error
                          :message "Token expired")))
           (signals lisp-blog.util.conditions:authentication-error
             (get-google-user-info "expired-token")))
      (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

(test get-google-user-info-network-error
  "異常系: ネットワークエラー（モック）"
  (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
    (unwind-protect
         (progn
           (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                 (lambda (url &rest args)
                   (declare (ignore url args))
                   (error 'lisp-blog.util.conditions:system-error
                          :message "Network error")))
           (signals lisp-blog.util.conditions:system-error
             (get-google-user-info "token")))
      (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

(test get-google-user-info-partial-info
  "エッジケース: 不完全なユーザー情報（モック）"
  (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
    (unwind-protect
         (progn
           (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                 (lambda (url &rest args)
                   (declare (ignore url args))
                   "{\"id\": \"123\"}"))
           (let ((result (get-google-user-info "token")))
             (is (not (null result)))
             (is (string= "123" (getf result :|id|)))
             ;; emailがない場合はnil
             (is (null (getf result :|email|)))))
      (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

(test get-google-user-info-japanese-name
  "エッジケース: 日本語の名前（モック）"
  (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
    (unwind-protect
         (progn
           (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                 (lambda (url &rest args)
                   (declare (ignore url args))
                   "{\"id\": \"123\", \"name\": \"田中太郎\", \"email\": \"tanaka@example.com\"}"))
           (let ((result (get-google-user-info "token")))
             (is (string= "田中太郎" (getf result :|name|)))))
      (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

(test get-google-user-info-with-picture
  "正常系: プロフィール画像URLを含む（モック）"
  (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
    (unwind-protect
         (progn
           (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                 (lambda (url &rest args)
                   (declare (ignore url args))
                   "{\"id\": \"123\", \"email\": \"test@example.com\", \"picture\": \"https://example.com/photo.jpg\"}"))
           (let ((result (get-google-user-info "token")))
             (is (string= "https://example.com/photo.jpg" (getf result :|picture|)))))
      (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))
