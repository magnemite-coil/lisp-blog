(in-package :cl-user)
(defpackage lisp-blog-test.service.oauth
  (:use :cl :fiveam)
  (:import-from :lisp-blog.service.oauth
                :process-google-callback
                :find-user-by-google-id
                :find-user-by-email
                :generate-username-from-email
                :ensure-unique-username
                :create-user-from-google-info)
  (:import-from :lisp-blog.model.user
                :user
                :user-id
                :user-username
                :user-email
                :user-google-id)
  (:import-from :lisp-blog-test
                :with-test-db)
  (:export :oauth-service-tests))
(in-package :lisp-blog-test.service.oauth)

(def-suite oauth-service-tests
  :in lisp-blog-test:lisp-blog-test-suite
  :description "OAuth認証サービスのテスト")

(in-suite oauth-service-tests)

;;; A. find-user-by-google-id関数のテスト

(test find-user-by-google-id-exists
  "正常系: GoogleユーザーIDでユーザーが見つかる"
  (with-test-db
    (let ((user (mito:create-dao 'user
                                 :username "testuser"
                                 :email "test@example.com"
                                 :google-id "123456789"
                                 :password nil)))
      (let ((found (find-user-by-google-id "123456789")))
        (is (not (null found)))
        (is (= (user-id user) (user-id found)))
        (is (string= "testuser" (user-username found)))))))

(test find-user-by-google-id-not-found
  "正常系: GoogleユーザーIDでユーザーが見つからない"
  (with-test-db
    (let ((result (find-user-by-google-id "non-existent-id")))
      (is (null result)))))

(test find-user-by-google-id-nil
  "異常系: google-idがnil"
  (with-test-db
    (let ((result (find-user-by-google-id nil)))
      (is (null result)))))

(test find-user-by-google-id-empty-string
  "エッジケース: google-idが空文字列"
  (with-test-db
    (let ((result (find-user-by-google-id "")))
      (is (null result)))))

;;; B. find-user-by-email関数のテスト

(test find-user-by-email-exists
  "正常系: メールアドレスでユーザーが見つかる"
  (with-test-db
    (let ((user (mito:create-dao 'user
                                 :username "emailuser"
                                 :email "email@example.com"
                                 :password nil)))
      (let ((found (find-user-by-email "email@example.com")))
        (is (not (null found)))
        (is (= (user-id user) (user-id found)))
        (is (string= "emailuser" (user-username found)))))))

(test find-user-by-email-not-found
  "正常系: メールアドレスでユーザーが見つからない"
  (with-test-db
    (let ((result (find-user-by-email "non-existent@example.com")))
      (is (null result)))))

(test find-user-by-email-nil
  "異常系: emailがnil"
  (with-test-db
    (let ((result (find-user-by-email nil)))
      (is (null result)))))

(test find-user-by-email-empty-string
  "エッジケース: emailが空文字列"
  (with-test-db
    (let ((result (find-user-by-email "")))
      (is (null result)))))

;;; C. generate-username-from-email関数のテスト

(test generate-username-from-email-normal
  "正常系: シンプルなメールアドレス"
  (is (string= "john" (generate-username-from-email "john@example.com"))))

(test generate-username-from-email-with-dots
  "正常系: ドットを含むメールアドレス"
  (is (string= "john.doe" (generate-username-from-email "john.doe@example.com"))))

(test generate-username-from-email-with-numbers
  "正常系: 数字を含むメールアドレス"
  (is (string= "user123" (generate-username-from-email "user123@example.com"))))

(test generate-username-from-email-with-plus
  "正常系: +記号を含むメールアドレス"
  (is (string= "john+test" (generate-username-from-email "john+test@example.com"))))

(test generate-username-from-email-no-at
  "エッジケース: @を含まない文字列"
  (is (string= "invalid-email" (generate-username-from-email "invalid-email"))))

(test generate-username-from-email-subdomain
  "正常系: サブドメインを含むメールアドレス"
  (is (string= "user" (generate-username-from-email "user@mail.example.com"))))

;;; D. ensure-unique-username関数のテスト

(test ensure-unique-username-available
  "正常系: ユーザー名が利用可能"
  (with-test-db
    (let ((username (ensure-unique-username "newuser")))
      (is (string= "newuser" username)))))

(test ensure-unique-username-collision-once
  "正常系: ユーザー名が既に存在（1回衝突）"
  (with-test-db
    (mito:create-dao 'user :username "john" :password nil)
    (let ((username (ensure-unique-username "john")))
      (is (string= "john2" username)))))

(test ensure-unique-username-collision-multiple
  "正常系: 複数回衝突"
  (with-test-db
    (mito:create-dao 'user :username "user" :password nil)
    (mito:create-dao 'user :username "user2" :password nil)
    (mito:create-dao 'user :username "user3" :password nil)
    (let ((username (ensure-unique-username "user")))
      (is (string= "user4" username)))))

(test ensure-unique-username-counter-increments
  "正常系: カウンターが正しくインクリメントされる"
  (with-test-db
    (mito:create-dao 'user :username "test" :password nil)
    (let ((username1 (ensure-unique-username "test")))
      (is (string= "test2" username1))
      (mito:create-dao 'user :username username1 :password nil)
      (let ((username2 (ensure-unique-username "test")))
        (is (string= "test3" username2))))))

;;; E. create-user-from-google-info関数のテスト

(test create-user-from-google-info-normal
  "正常系: Googleユーザー情報から新規ユーザー作成"
  (with-test-db
    (let* ((google-info (list :|id| "123456789"
                              :|email| "test@example.com"
                              :|name| "Test User"))
           (user (create-user-from-google-info google-info)))
      (is (not (null user)))
      (is (string= "Test User" (user-username user)))
      (is (string= "test@example.com" (user-email user)))
      (is (string= "123456789" (user-google-id user)))
      (is (null (slot-value user 'lisp-blog.model.user::password))))))

(test create-user-from-google-info-no-name
  "正常系: 名前がない場合はメールアドレスから生成"
  (with-test-db
    (let* ((google-info (list :|id| "987654321"
                              :|email| "user@example.com"))
           (user (create-user-from-google-info google-info)))
      (is (string= "user" (user-username user)))
      (is (string= "user@example.com" (user-email user)))
      (is (string= "987654321" (user-google-id user))))))

(test create-user-from-google-info-japanese-name
  "正常系: 日本語の名前"
  (with-test-db
    (let* ((google-info (list :|id| "111222333"
                              :|email| "tanaka@example.com"
                              :|name| "田中太郎"))
           (user (create-user-from-google-info google-info)))
      (is (string= "田中太郎" (user-username user))))))

(test create-user-from-google-info-username-collision
  "正常系: ユーザー名が既に存在する場合"
  (with-test-db
    (mito:create-dao 'user :username "Test User" :password nil)
    (let* ((google-info (list :|id| "444555666"
                              :|email| "another@example.com"
                              :|name| "Test User"))
           (user (create-user-from-google-info google-info)))
      (is (string= "Test User2" (user-username user))))))

;;; F. process-google-callback関数のテスト（統合テスト）

(test process-google-callback-existing-user
  "正常系: 既存ユーザーのログイン（モック使用）"
  (with-test-db
    (let ((original-exchange (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token))
          (original-get-info (symbol-function 'lisp-blog.util.oauth:get-google-user-info)))
      (unwind-protect
           (progn
             ;; 既存ユーザーを作成
             (mito:create-dao 'user
                              :username "existinguser"
                              :email "existing@example.com"
                              :google-id "existing-google-id-123"
                              :password nil)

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
               (is (not (null result)))
               (is (consp result))
               (let ((user (car result))
                     (session-id (cdr result)))
                 (is (not (null user)))
                 (is (string= "existinguser" (user-username user)))
                 (is (stringp session-id))
                 (is (> (length session-id) 0)))))

        ;; クリーンアップ
        (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)
        (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info) original-get-info)))))

(test process-google-callback-new-user
  "正常系: 新規ユーザーの登録（モック使用）"
  (with-test-db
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
               (is (not (null result)))
               (let ((user (car result))
                     (session-id (cdr result)))
                 (is (string= "New User" (user-username user)))
                 (is (string= "newuser@example.com" (user-email user)))
                 (is (string= "new-google-id-456" (user-google-id user)))
                 (is (stringp session-id)))))

        ;; クリーンアップ
        (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)
        (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info) original-get-info)))))

(test process-google-callback-link-existing-email
  "正常系: メールアドレスが既存ユーザーと一致する場合はGoogleIDを紐付け"
  (with-test-db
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
                   (is (= (user-id existing-user) (user-id user)))
                   (is (string= "emailuser" (user-username user)))
                   ;; GoogleユーザーIDが紐付けられている
                   (is (string= "link-google-id-789" (user-google-id user)))))))

        ;; クリーンアップ
        (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)
        (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info) original-get-info)))))

(test process-google-callback-token-exchange-error
  "異常系: トークン交換エラー（モック使用）"
  (with-test-db
    (let ((original-exchange (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token)
                   (lambda (code)
                     (declare (ignore code))
                     (error "Token exchange failed")))

             (signals error
               (process-google-callback "invalid-code")))

        (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)))))

(test process-google-callback-user-info-error
  "異常系: ユーザー情報取得エラー（モック使用）"
  (with-test-db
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

             (signals error
               (process-google-callback "test-code")))

        (setf (symbol-function 'lisp-blog.util.oauth:exchange-code-for-token) original-exchange)
        (setf (symbol-function 'lisp-blog.util.oauth:get-google-user-info) original-get-info)))))
