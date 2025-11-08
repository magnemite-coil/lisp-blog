(in-package :lisp-blog-test)

;;; OAuth ユーティリティのテストスイート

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

(deftest oauth-util-tests
  (testing "generate-oauth-state-basic"
    (let ((state (lisp-blog.util.oauth:generate-oauth-state)))
      (ok (stringp state)
          "stateが文字列")
      (ok (>= (length state) 24)
          "十分な長さ")))

  (testing "generate-oauth-state-unique"
    (let ((states (loop repeat 10 collect (lisp-blog.util.oauth:generate-oauth-state))))
      (ok (= 10 (length (remove-duplicates states :test #'string=)))
          "毎回異なる値を生成")))

  (testing "generate-oauth-state-base64-format"
    (let ((state (lisp-blog.util.oauth:generate-oauth-state)))
      (ok (every (lambda (c)
                   (or (alphanumericp c)
                       (char= c #\+)
                       (char= c #\/)
                       (char= c #\=)))
                 state)
          "Base64形式の文字列")))

  (testing "generate-oauth-state-entropy"
    (let ((states (loop repeat 100 collect (lisp-blog.util.oauth:generate-oauth-state))))
      (ok (= 100 (length (remove-duplicates states :test #'string=)))
          "十分なエントロピー（重複なし）")))

  ;;; B. make-google-auth-url関数のテスト

  (testing "make-google-auth-url-basic"
    (setup-test-env)
    (unwind-protect
         (let ((url (lisp-blog.util.oauth:make-google-auth-url "test-state-123")))
           (ok (stringp url)
               "URLが文字列")
           (ok (search "https://accounts.google.com/o/oauth2/v2/auth" url)
               "正しいエンドポイント")
           (ok (search "client_id=test-client-id-123" url)
               "client_idを含む")
           (ok (search "state=test-state-123" url)
               "stateを含む"))
      (clear-test-env)))

  (testing "make-google-auth-url-contains-required-params"
    (setup-test-env)
    (unwind-protect
         (let ((url (lisp-blog.util.oauth:make-google-auth-url "state")))
           (ok (search "response_type=code" url)
               "response_typeを含む")
           (ok (search "scope=" url)
               "scopeを含む")
           (ok (or (search "scope=openid" url)
                   (search "scope=openid%20" url))
               "openid scopeを含む"))
      (clear-test-env)))

  (testing "make-google-auth-url-redirect-uri"
    (setup-test-env)
    (unwind-protect
         (let ((url (lisp-blog.util.oauth:make-google-auth-url "state")))
           (ok (search "redirect_uri=http%3A%2F%2Flocalhost%3A8080%2Fapi%2Fauth%2Fgoogle%2Fcallback" url)
               "redirect_uriがエンコードされて含まれる"))
      (clear-test-env)))

  (testing "make-google-auth-url-with-special-chars"
    (setup-test-env)
    (unwind-protect
         (let ((url (lisp-blog.util.oauth:make-google-auth-url "state+with/special=chars")))
           (ok (stringp url)
               "特殊文字を含むstate")
           (ok (search "state=" url)
               "URLエンコードされている"))
      (clear-test-env)))

  (testing "make-google-auth-url-scopes"
    (setup-test-env)
    (unwind-protect
         (let ((url (lisp-blog.util.oauth:make-google-auth-url "state")))
           (ok (or (search "openid" url)
                   (search "profile" url)
                   (search "email" url))
               "必要なscopeを含む"))
      (clear-test-env)))

  ;;; C. exchange-code-for-token関数のテスト（モック使用）

  (testing "exchange-code-for-token-success"
    (setup-test-env)
    (unwind-protect
         (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
           (unwind-protect
                (progn
                  (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                        (lambda (url &rest args)
                          (declare (ignore url args))
                          "{\"access_token\": \"mock-access-token-123\", \"token_type\": \"Bearer\", \"expires_in\": 3600}"))
                  (let ((result (lisp-blog.util.oauth:exchange-code-for-token "valid-code")))
                    (ok (not (null result))
                        "結果を取得")
                    (ok (string= "mock-access-token-123" (getf result :|access_token|))
                        "access_tokenが正しい")))
             (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
      (clear-test-env)))

  (testing "exchange-code-for-token-with-refresh-token"
    (setup-test-env)
    (unwind-protect
         (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
           (unwind-protect
                (progn
                  (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                        (lambda (url &rest args)
                          (declare (ignore url args))
                          "{\"access_token\": \"token\", \"refresh_token\": \"refresh\", \"expires_in\": 3600}"))
                  (let ((result (lisp-blog.util.oauth:exchange-code-for-token "code")))
                    (ok (string= "token" (getf result :|access_token|))
                        "access_tokenが正しい")
                    (ok (string= "refresh" (getf result :|refresh_token|))
                        "refresh_tokenが正しい")))
             (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
      (clear-test-env)))

  (testing "exchange-code-for-token-invalid-code"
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
                  (ok (signals lisp-blog.util.conditions:validation-error
                        (lisp-blog.util.oauth:exchange-code-for-token "invalid-code"))
                      "無効なコードでエラー"))
             (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
      (clear-test-env)))

  (testing "exchange-code-for-token-network-error"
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
                  (ok (signals lisp-blog.util.conditions:system-error
                        (lisp-blog.util.oauth:exchange-code-for-token "code"))
                      "ネットワークエラー"))
             (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
      (clear-test-env)))

  (testing "exchange-code-for-token-invalid-json"
    (setup-test-env)
    (unwind-protect
         (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
           (unwind-protect
                (progn
                  (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                        (lambda (url &rest args)
                          (declare (ignore url args))
                          "{invalid json"))
                  (ok (signals lisp-blog.util.conditions:system-error
                        (lisp-blog.util.oauth:exchange-code-for-token "code"))
                      "不正なJSONでエラー"))
             (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
      (clear-test-env)))

  (testing "exchange-code-for-token-empty-response"
    (setup-test-env)
    (unwind-protect
         (let ((original-safe-post (symbol-function 'lisp-blog.util.http-client:safe-post)))
           (unwind-protect
                (progn
                  (setf (symbol-function 'lisp-blog.util.http-client:safe-post)
                        (lambda (url &rest args)
                          (declare (ignore url args))
                          "{}"))
                  (let ((result (lisp-blog.util.oauth:exchange-code-for-token "code")))
                    (ok (null (getf result :|access_token|))
                        "空のJSONではaccess_tokenがない")))
             (setf (symbol-function 'lisp-blog.util.http-client:safe-post) original-safe-post)))
      (clear-test-env)))

  ;;; D. get-google-user-info関数のテスト（モック使用）

  (testing "get-google-user-info-success"
    (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                   (lambda (url &rest args)
                     (declare (ignore url args))
                     "{\"id\": \"123456789\", \"email\": \"test@example.com\", \"verified_email\": true, \"name\": \"Test User\"}"))
             (let ((result (lisp-blog.util.oauth:get-google-user-info "mock-token")))
               (ok (not (null result))
                   "結果を取得")
               (ok (string= "123456789" (getf result :|id|))
                   "IDが正しい")
               (ok (string= "test@example.com" (getf result :|email|))
                   "emailが正しい")))
        (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

  (testing "get-google-user-info-email-not-verified"
    (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                   (lambda (url &rest args)
                     (declare (ignore url args))
                     "{\"id\": \"123\", \"email\": \"test@example.com\", \"verified_email\": false}"))
             (let ((result (lisp-blog.util.oauth:get-google-user-info "token")))
               (ok (not (null result))
                   "結果を取得")
               (ok (not (getf result :|verified_email|))
                   "verified_emailがfalse")))
        (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

  (testing "get-google-user-info-invalid-token"
    (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                   (lambda (url &rest args)
                     (declare (ignore url args))
                     (error 'lisp-blog.util.conditions:authentication-error
                            :message "Invalid token")))
             (ok (signals lisp-blog.util.conditions:authentication-error
                   (lisp-blog.util.oauth:get-google-user-info "invalid-token"))
                 "無効なトークンでエラー"))
        (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

  (testing "get-google-user-info-expired-token"
    (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                   (lambda (url &rest args)
                     (declare (ignore url args))
                     (error 'lisp-blog.util.conditions:authentication-error
                            :message "Token expired")))
             (ok (signals lisp-blog.util.conditions:authentication-error
                   (lisp-blog.util.oauth:get-google-user-info "expired-token"))
                 "期限切れトークンでエラー"))
        (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

  (testing "get-google-user-info-network-error"
    (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                   (lambda (url &rest args)
                     (declare (ignore url args))
                     (error 'lisp-blog.util.conditions:system-error
                            :message "Network error")))
             (ok (signals lisp-blog.util.conditions:system-error
                   (lisp-blog.util.oauth:get-google-user-info "token"))
                 "ネットワークエラー"))
        (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

  (testing "get-google-user-info-partial-info"
    (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                   (lambda (url &rest args)
                     (declare (ignore url args))
                     "{\"id\": \"123\"}"))
             (let ((result (lisp-blog.util.oauth:get-google-user-info "token")))
               (ok (not (null result))
                   "結果を取得")
               (ok (string= "123" (getf result :|id|))
                   "IDが正しい")
               (ok (null (getf result :|email|))
                   "emailがない場合はnil")))
        (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

  (testing "get-google-user-info-japanese-name"
    (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                   (lambda (url &rest args)
                     (declare (ignore url args))
                     "{\"id\": \"123\", \"name\": \"田中太郎\", \"email\": \"tanaka@example.com\"}"))
             (let ((result (lisp-blog.util.oauth:get-google-user-info "token")))
               (ok (string= "田中太郎" (getf result :|name|))
                   "日本語の名前")))
        (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get))))

  (testing "get-google-user-info-with-picture"
    (let ((original-safe-get (symbol-function 'lisp-blog.util.http-client:safe-get)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lisp-blog.util.http-client:safe-get)
                   (lambda (url &rest args)
                     (declare (ignore url args))
                     "{\"id\": \"123\", \"email\": \"test@example.com\", \"picture\": \"https://example.com/photo.jpg\"}"))
             (let ((result (lisp-blog.util.oauth:get-google-user-info "token")))
               (ok (string= "https://example.com/photo.jpg" (getf result :|picture|))
                   "プロフィール画像URLを含む")))
        (setf (symbol-function 'lisp-blog.util.http-client:safe-get) original-safe-get)))))
