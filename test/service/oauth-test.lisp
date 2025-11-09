(in-package :lisp-blog-test)

;;; OAuth認証サービスのテストスイート（Rove版）

(deftest oauth-service-tests
  ;;; A. find-user-by-google-id関数のテスト

  (testing "find-user-by-google-id-exists: 正常系: GoogleユーザーIDでユーザーが見つかる"
    (with-empty-db
      (let ((user (mito:create-dao 'user
                                   :username "testuser"
                                   :email "test@example.com"
                                   :google-id "123456789"
                                   :password "")))
        (let ((found (find-user-by-google-id "123456789")))
          (ok (not (null found)))
          (ok (= (user-id user) (user-id found)))
          (ok (string= "testuser" (user-username found)))))))

  (testing "find-user-by-google-id-not-found: 正常系: GoogleユーザーIDでユーザーが見つからない"
    (with-empty-db
      (let ((result (find-user-by-google-id "non-existent-id")))
        (ok (null result)))))

  (testing "find-user-by-google-id-nil: 異常系: google-idがnil"
    (with-empty-db
      (let ((result (find-user-by-google-id nil)))
        (ok (null result)))))

  (testing "find-user-by-google-id-empty-string: エッジケース: google-idが空文字列"
    (with-empty-db
      (let ((result (find-user-by-google-id "")))
        (ok (null result)))))

  ;;; B. find-user-by-email関数のテスト

  (testing "find-user-by-email-exists: 正常系: メールアドレスでユーザーが見つかる"
    (with-empty-db
      (let ((user (mito:create-dao 'user
                                   :username "emailuser"
                                   :email "email@example.com"
                                   :password "")))
        (let ((found (find-user-by-email "email@example.com")))
          (ok (not (null found)))
          (ok (= (user-id user) (user-id found)))
          (ok (string= "emailuser" (user-username found)))))))

  (testing "find-user-by-email-not-found: 正常系: メールアドレスでユーザーが見つからない"
    (with-empty-db
      (let ((result (find-user-by-email "non-existent@example.com")))
        (ok (null result)))))

  (testing "find-user-by-email-nil: 異常系: emailがnil"
    (with-empty-db
      (let ((result (find-user-by-email nil)))
        (ok (null result)))))

  (testing "find-user-by-email-empty-string: エッジケース: emailが空文字列"
    (with-empty-db
      (let ((result (find-user-by-email "")))
        (ok (null result)))))

  ;;; C. generate-username-from-email関数のテスト

  (testing "generate-username-from-email-normal: 正常系: シンプルなメールアドレス"
    (ok (string= "john" (generate-username-from-email "john@example.com"))))

  (testing "generate-username-from-email-with-dots: 正常系: ドットを含むメールアドレス"
    (ok (string= "john.doe" (generate-username-from-email "john.doe@example.com"))))

  (testing "generate-username-from-email-with-numbers: 正常系: 数字を含むメールアドレス"
    (ok (string= "user123" (generate-username-from-email "user123@example.com"))))

  (testing "generate-username-from-email-with-plus: 正常系: +記号を含むメールアドレス"
    (ok (string= "john+test" (generate-username-from-email "john+test@example.com"))))

  (testing "generate-username-from-email-no-at: エッジケース: @を含まない文字列"
    (ok (string= "invalid-email" (generate-username-from-email "invalid-email"))))

  (testing "generate-username-from-email-subdomain: 正常系: サブドメインを含むメールアドレス"
    (ok (string= "user" (generate-username-from-email "user@mail.example.com"))))

  ;;; D. ensure-unique-username関数のテスト

  (testing "ensure-unique-username-available: 正常系: ユーザー名が利用可能"
    (with-empty-db
      (let ((username (ensure-unique-username "newuser")))
        (ok (string= "newuser" username)))))

  (testing "ensure-unique-username-collision-once: 正常系: ユーザー名が既に存在（1回衝突）"
    (with-empty-db
      (mito:create-dao 'user :username "john" :password "")
      (let ((username (ensure-unique-username "john")))
        (ok (string= "john2" username)))))

  (testing "ensure-unique-username-collision-multiple: 正常系: 複数回衝突"
    (with-empty-db
      (mito:create-dao 'user :username "user" :password "")
      (mito:create-dao 'user :username "user2" :password "")
      (mito:create-dao 'user :username "user3" :password "")
      (let ((username (ensure-unique-username "user")))
        (ok (string= "user4" username)))))

  (testing "ensure-unique-username-counter-increments: 正常系: カウンターが正しくインクリメントされる"
    (with-empty-db
      (mito:create-dao 'user :username "test" :password "")
      (let ((username1 (ensure-unique-username "test")))
        (ok (string= "test2" username1))
        (mito:create-dao 'user :username username1 :password "")
        (let ((username2 (ensure-unique-username "test")))
          (ok (string= "test3" username2))))))

  ;;; E. create-user-from-google-info関数のテスト

  (testing "create-user-from-google-info-normal: 正常系: Googleユーザー情報から新規ユーザー作成"
    (with-empty-db
      (let* ((google-info (list :|id| "123456789"
                                :|email| "test@example.com"
                                :|name| "Test User"))
             (user (create-user-from-google-info google-info)))
        (ok (not (null user)))
        (ok (string= "Test User" (user-username user)))
        (ok (string= "test@example.com" (user-email user)))
        (ok (string= "123456789" (user-google-id user)))
        (ok (string= "" (slot-value user 'lisp-blog.model.user::password))))))  ; OAuth users have empty string password

  (testing "create-user-from-google-info-no-name: 正常系: 名前がない場合はメールアドレスから生成"
    (with-empty-db
      (let* ((google-info (list :|id| "987654321"
                                :|email| "user@example.com"))
             (user (create-user-from-google-info google-info)))
        (ok (string= "user" (user-username user)))
        (ok (string= "user@example.com" (user-email user)))
        (ok (string= "987654321" (user-google-id user))))))

  (testing "create-user-from-google-info-japanese-name: 正常系: 日本語の名前"
    (with-empty-db
      (let* ((google-info (list :|id| "111222333"
                                :|email| "tanaka@example.com"
                                :|name| "田中太郎"))
             (user (create-user-from-google-info google-info)))
        (ok (string= "田中太郎" (user-username user))))))

  (testing "create-user-from-google-info-username-collision: 正常系: ユーザー名が既に存在する場合"
    (with-empty-db
      (mito:create-dao 'user :username "Test User" :password "")
      (let* ((google-info (list :|id| "444555666"
                                :|email| "another@example.com"
                                :|name| "Test User"))
             (user (create-user-from-google-info google-info)))
        (ok (string= "Test User2" (user-username user))))))

  ;;; F. process-google-callback関数のテスト（統合テスト）

  (testing "process-google-callback-existing-user: 正常系: 既存ユーザーのログイン（モック使用）"
    (with-empty-db
      (let ((original-exchange (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token))
            (original-get-info (symbol-function 'lisp-blog.util.oauth:get-google-user-info)))
        (unwind-protect
             (progn
               ;; 既存ユーザーを作成
               (mito:create-dao 'user
                                :username "existinguser"
                                :email "existing@example.com"
                                :google-id "existing-google-id-123"
                                :password "")

               ;; モック設定
               (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token)
                     (lambda (code)
                       (declare (ignore code))
                       (list :|access_token| "mock-token")))

               (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info)
                     (lambda (token)
                       (declare (ignore token))
                       (list :|id| "existing-google-id-123"
                             :|email| "existing@example.com"
                             :|name| "Existing User")))

               ;; テスト実行
               (let ((result (process-google-callback "test-code")))
                 (ok (not (null result)))
                 (ok (consp result))
                 (let ((user (car result))
                       (session-id (cdr result)))
                   (ok (not (null user)))
                   (ok (string= "existinguser" (user-username user)))
                   (ok (stringp session-id))
                   (ok (> (length session-id) 0)))))

          ;; クリーンアップ
          (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)
          (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info) original-get-info)))))

  (testing "process-google-callback-new-user: 正常系: 新規ユーザーの登録（モック使用）"
    (with-empty-db
      (let ((original-exchange (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token))
            (original-get-info (symbol-function 'lisp-blog.util.oauth:get-google-user-info)))
        (unwind-protect
             (progn
               ;; モック設定
               (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token)
                     (lambda (code)
                       (declare (ignore code))
                       (list :|access_token| "mock-token")))

               (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info)
                     (lambda (token)
                       (declare (ignore token))
                       (list :|id| "new-google-id-456"
                             :|email| "newuser@example.com"
                             :|name| "New User")))

               ;; テスト実行
               (let ((result (process-google-callback "test-code")))
                 (ok (not (null result)))
                 (let ((user (car result))
                       (session-id (cdr result)))
                   (ok (string= "New User" (user-username user)))
                   (ok (string= "newuser@example.com" (user-email user)))
                   (ok (string= "new-google-id-456" (user-google-id user)))
                   (ok (stringp session-id)))))

          ;; クリーンアップ
          (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)
          (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info) original-get-info)))))

  (testing "process-google-callback-link-existing-email: 正常系: メールアドレスが既存ユーザーと一致する場合はGoogleIDを紐付け"
    (with-empty-db
      (let ((original-exchange (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token))
            (original-get-info (symbol-function 'lisp-blog.util.oauth:get-google-user-info)))
        (unwind-protect
             (progn
               ;; 既存ユーザー（google-idなし）を作成
               (let ((existing-user (mito:create-dao 'user
                                                     :username "emailuser"
                                                     :email "link@example.com"
                                                     :password "hashed-password")))

                 ;; モック設定
                 (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token)
                       (lambda (code)
                         (declare (ignore code))
                         (list :|access_token| "mock-token")))

                 (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info)
                       (lambda (token)
                         (declare (ignore token))
                         (list :|id| "link-google-id-789"
                               :|email| "link@example.com"
                               :|name| "Link User")))

                 ;; テスト実行
                 (let ((result (process-google-callback "test-code")))
                   (let ((user (car result)))
                     ;; 既存ユーザーが返される
                     (ok (= (user-id existing-user) (user-id user)))
                     (ok (string= "emailuser" (user-username user)))
                     ;; GoogleユーザーIDが紐付けられている
                     (ok (string= "link-google-id-789" (user-google-id user)))))))

          ;; クリーンアップ
          (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)
          (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info) original-get-info)))))

  (testing "process-google-callback-token-exchange-error: 異常系: トークン交換エラー（モック使用）"
    (with-empty-db
      (let ((original-exchange (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token)))
        (unwind-protect
             (progn
               (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token)
                     (lambda (code)
                       (declare (ignore code))
                       (error "Token exchange failed")))

               (ok (signals error
                     (process-google-callback "invalid-code"))))

          (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)))))

  (testing "process-google-callback-user-info-error: 異常系: ユーザー情報取得エラー（モック使用）"
    (with-empty-db
      (let ((original-exchange (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token))
            (original-get-info (symbol-function 'lisp-blog.util.oauth:get-google-user-info)))
        (unwind-protect
             (progn
               (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token)
                     (lambda (code)
                       (declare (ignore code))
                       (list :|access_token| "mock-token")))

               (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info)
                     (lambda (token)
                       (declare (ignore token))
                       (error "User info fetch failed")))

               (ok (signals error
                     (process-google-callback "test-code"))))

          (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)
          (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info) original-get-info))))))
