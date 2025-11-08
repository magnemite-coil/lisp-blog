(in-package :lisp-blog-test)

;;; Conditionsのテストスイート

(deftest conditions-tests

;;; 基底条件（lisp-blog-error）のテスト

  (testing "lisp-blog-error-basic - 基底エラー条件の基本的な生成と読み取り"
  (let ((err (make-condition 'lisp-blog.util.conditions:lisp-blog-error
                             :code :test-error
                             :message "Test error message")))
    (ok (typep err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (eq :test-error (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Test error message" (lisp-blog.util.conditions:error-message err)))
    (ok (null (lisp-blog.util.conditions:error-details err)))))

  (testing "lisp-blog-error-with-details - 詳細情報付きエラー条件"
  (let ((err (make-condition 'lisp-blog.util.conditions:lisp-blog-error
                             :code :test-error
                             :message "Error with details"
                             :details (list :|info| "additional info"
                                           :|count| 42))))
    (ok (eq :test-error (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Error with details" (lisp-blog.util.conditions:error-message err)))
    (let ((details (lisp-blog.util.conditions:error-details err)))
      (ok (string= "additional info" (getf details :|info|)))
      (ok (= 42 (getf details :|count|))))))

  (testing "lisp-blog-error-print-object - エラー条件の文字列表現"
  (let ((err (make-condition 'lisp-blog.util.conditions:lisp-blog-error
                             :code :test-error
                             :message "Test message")))
    (let ((printed (princ-to-string err)))
      ;; プリント表現にエラーコードとメッセージが含まれていること
      (ok (search "TEST-ERROR" (string-upcase printed)))
      (ok (search "Test message" printed)))))

;;; バリデーションエラーのテスト

  (testing "validation-error-basic - バリデーションエラーの基本的な生成"
  (let ((err (make-condition 'lisp-blog.util.conditions:validation-error
                             :message "Username is required"
                             :field "username")))
    (ok (typep err 'lisp-blog.util.conditions:validation-error))
    (ok (typep err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (eq :validation-error (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Username is required" (lisp-blog.util.conditions:error-message err)))
    (ok (string= "username" (lisp-blog.util.conditions:error-field err)))))

  (testing "validation-error-without-field - フィールド指定なしのバリデーションエラー"
  (let ((err (make-condition 'lisp-blog.util.conditions:validation-error
                             :message "Invalid input")))
    (ok (eq :validation-error (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Invalid input" (lisp-blog.util.conditions:error-message err)))
    (ok (null (lisp-blog.util.conditions:error-field err)))))

  (testing "validation-error-with-details - 詳細情報付きバリデーションエラー"
  (let ((err (make-condition 'lisp-blog.util.conditions:validation-error
                             :message "Password too short"
                             :field "password"
                             :details (list :|min_length| 8
                                           :|actual_length| 5))))
    (ok (string= "password" (lisp-blog.util.conditions:error-field err)))
    (let ((details (lisp-blog.util.conditions:error-details err)))
      (ok (= 8 (getf details :|min_length|)))
      (ok (= 5 (getf details :|actual_length|))))))

;;; 認証エラーのテスト

  (testing "authentication-error-basic - 認証エラーの基本的な生成"
  (let ((err (make-condition 'lisp-blog.util.conditions:authentication-error
                             :code :auth-required
                             :message "Authentication required")))
    (ok (typep err 'lisp-blog.util.conditions:authentication-error))
    (ok (typep err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (eq :auth-required (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Authentication required" (lisp-blog.util.conditions:error-message err)))))

  (testing "authentication-error-invalid-credentials - 認証情報不正エラー"
  (let ((err (make-condition 'lisp-blog.util.conditions:authentication-error
                             :code :auth-invalid-credentials
                             :message "Invalid username or password")))
    (ok (eq :auth-invalid-credentials (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Invalid username or password" (lisp-blog.util.conditions:error-message err)))))

  (testing "authentication-error-session-expired - セッション期限切れエラー"
  (let ((err (make-condition 'lisp-blog.util.conditions:authentication-error
                             :code :auth-session-expired
                             :message "Session expired")))
    (ok (eq :auth-session-expired (lisp-blog.util.conditions:error-code err)))))

;;; 認可エラーのテスト

  (testing "authorization-error-basic - 認可エラーの基本的な生成"
  (let ((err (make-condition 'lisp-blog.util.conditions:authorization-error
                             :message "Permission denied")))
    (ok (typep err 'lisp-blog.util.conditions:authorization-error))
    (ok (typep err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (eq :authorization-error (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Permission denied" (lisp-blog.util.conditions:error-message err)))))

  (testing "authorization-error-with-details - 詳細情報付き認可エラー"
  (let ((err (make-condition 'lisp-blog.util.conditions:authorization-error
                             :message "Cannot edit other user's post"
                             :details (list :|post_id| 123
                                           :|owner_id| 1
                                           :|current_user_id| 2))))
    (ok (eq :authorization-error (lisp-blog.util.conditions:error-code err)))
    (let ((details (lisp-blog.util.conditions:error-details err)))
      (ok (= 123 (getf details :|post_id|)))
      (ok (= 1 (getf details :|owner_id|)))
      (ok (= 2 (getf details :|current_user_id|))))))

;;; リソース未検出エラーのテスト

  (testing "resource-not-found-error-basic - リソース未検出エラーの基本的な生成"
  (let ((err (make-condition 'lisp-blog.util.conditions:resource-not-found-error
                             :message "Post not found"
                             :resource-type "post"
                             :resource-id 999)))
    (ok (typep err 'lisp-blog.util.conditions:resource-not-found-error))
    (ok (typep err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (eq :resource-not-found (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Post not found" (lisp-blog.util.conditions:error-message err)))
    (ok (string= "post" (lisp-blog.util.conditions:resource-type err)))
    (ok (= 999 (lisp-blog.util.conditions:resource-id err)))))

  (testing "resource-not-found-error-without-id - ID指定なしのリソース未検出エラー"
  (let ((err (make-condition 'lisp-blog.util.conditions:resource-not-found-error
                             :message "User not found"
                             :resource-type "user")))
    (ok (eq :resource-not-found (lisp-blog.util.conditions:error-code err)))
    (ok (string= "user" (lisp-blog.util.conditions:resource-type err)))
    (ok (null (lisp-blog.util.conditions:resource-id err)))))

  (testing "resource-not-found-error-default-resource-type - デフォルトのリソースタイプ"
  (let ((err (make-condition 'lisp-blog.util.conditions:resource-not-found-error
                             :message "Resource not found")))
    (ok (string= "resource" (lisp-blog.util.conditions:resource-type err)))))

;;; リソース競合エラーのテスト

  (testing "resource-conflict-error-basic - リソース競合エラーの基本的な生成"
  (let ((err (make-condition 'lisp-blog.util.conditions:resource-conflict-error
                             :message "Username already exists"
                             :resource-type "user")))
    (ok (typep err 'lisp-blog.util.conditions:resource-conflict-error))
    (ok (typep err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (eq :resource-conflict (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Username already exists" (lisp-blog.util.conditions:error-message err)))
    (ok (string= "user" (lisp-blog.util.conditions:resource-type err)))))

  (testing "resource-conflict-error-with-details - 詳細情報付きリソース競合エラー"
  (let ((err (make-condition 'lisp-blog.util.conditions:resource-conflict-error
                             :message "Username 'admin' already exists"
                             :resource-type "user"
                             :details (list :|username| "admin"
                                           :|existing_user_id| 1))))
    (ok (eq :resource-conflict (lisp-blog.util.conditions:error-code err)))
    (let ((details (lisp-blog.util.conditions:error-details err)))
      (ok (string= "admin" (getf details :|username|)))
      (ok (= 1 (getf details :|existing_user_id|))))))

;;; ビジネスロジックエラーのテスト

  (testing "business-logic-error-basic - ビジネスロジックエラーの基本的な生成"
  (let ((err (make-condition 'lisp-blog.util.conditions:business-logic-error
                             :code :already-published
                             :message "Post is already published")))
    (ok (typep err 'lisp-blog.util.conditions:business-logic-error))
    (ok (typep err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (eq :already-published (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Post is already published" (lisp-blog.util.conditions:error-message err)))))

  (testing "business-logic-error-custom-codes - 各種ビジネスロジックエラーコード"
  (let ((err1 (make-condition 'lisp-blog.util.conditions:business-logic-error
                              :code :already-draft
                              :message "Post is already in draft state"))
        (err2 (make-condition 'lisp-blog.util.conditions:business-logic-error
                              :code :invalid-state
                              :message "Invalid post state transition")))
    (ok (eq :already-draft (lisp-blog.util.conditions:error-code err1)))
    (ok (eq :invalid-state (lisp-blog.util.conditions:error-code err2)))))

  (testing "business-logic-error-with-details - 詳細情報付きビジネスロジックエラー"
  (let ((err (make-condition 'lisp-blog.util.conditions:business-logic-error
                             :code :already-published
                             :message "Cannot publish already published post"
                             :details (list :|post_id| 42
                                           :|current_status| "published"
                                           :|requested_status| "published"))))
    (ok (eq :already-published (lisp-blog.util.conditions:error-code err)))
    (let ((details (lisp-blog.util.conditions:error-details err)))
      (ok (= 42 (getf details :|post_id|)))
      (ok (string= "published" (getf details :|current_status|)))
      (ok (string= "published" (getf details :|requested_status|))))))

;;; システムエラーのテスト

  (testing "system-error-basic - システムエラーの基本的な生成"
  (let ((err (make-condition 'lisp-blog.util.conditions:system-error
                             :message "Database connection failed")))
    (ok (typep err 'lisp-blog.util.conditions:system-error))
    (ok (typep err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (eq :system-error (lisp-blog.util.conditions:error-code err)))
    (ok (string= "Database connection failed" (lisp-blog.util.conditions:error-message err)))))

  (testing "system-error-with-details - 詳細情報付きシステムエラー"
  (let ((err (make-condition 'lisp-blog.util.conditions:system-error
                             :message "Database timeout"
                             :details (list :|timeout_seconds| 30
                                           :|query| "SELECT * FROM posts"))))
    (ok (eq :system-error (lisp-blog.util.conditions:error-code err)))
    (let ((details (lisp-blog.util.conditions:error-details err)))
      (ok (= 30 (getf details :|timeout_seconds|)))
      (ok (string= "SELECT * FROM posts" (getf details :|query|))))))

;;; エラー条件の継承関係テスト

  (testing "condition-inheritance - エラー条件の継承関係が正しいこと"
  (let ((base-err (make-condition 'lisp-blog.util.conditions:lisp-blog-error
                                  :code :test
                                  :message "test"))
        (val-err (make-condition 'lisp-blog.util.conditions:validation-error
                                 :message "test"))
        (auth-err (make-condition 'lisp-blog.util.conditions:authentication-error
                                  :code :auth-required
                                  :message "test"))
        (authz-err (make-condition 'lisp-blog.util.conditions:authorization-error
                                   :message "test"))
        (res-not-found (make-condition 'lisp-blog.util.conditions:resource-not-found-error
                                       :message "test"))
        (res-conflict (make-condition 'lisp-blog.util.conditions:resource-conflict-error
                                      :message "test"))
        (biz-err (make-condition 'lisp-blog.util.conditions:business-logic-error
                                 :code :test
                                 :message "test"))
        (sys-err (make-condition 'lisp-blog.util.conditions:system-error
                                 :message "test")))

    ;; すべてのエラーはlisp-blog-errorを継承している
    (ok (typep base-err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (typep val-err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (typep auth-err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (typep authz-err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (typep res-not-found 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (typep res-conflict 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (typep biz-err 'lisp-blog.util.conditions:lisp-blog-error))
    (ok (typep sys-err 'lisp-blog.util.conditions:lisp-blog-error))

    ;; すべてのエラーはerrorを継承している
    (ok (typep base-err 'error))
    (ok (typep val-err 'error))
    (ok (typep auth-err 'error))))

;;; エラー条件のシグナル（発生）テスト

  (testing "signal-validation-error - バリデーションエラーのシグナル"
    (ok (handler-case
            (progn
              (error 'lisp-blog.util.conditions:validation-error
                     :message "Test validation error"
                     :field "test-field")
              nil)
          (lisp-blog.util.conditions:validation-error () t))))

  (testing "signal-authentication-error - 認証エラーのシグナル"
    (ok (handler-case
            (progn
              (error 'lisp-blog.util.conditions:authentication-error
                     :code :auth-required
                     :message "Test auth error")
              nil)
          (lisp-blog.util.conditions:authentication-error () t))))

  (testing "signal-authorization-error - 認可エラーのシグナル"
    (ok (handler-case
            (progn
              (error 'lisp-blog.util.conditions:authorization-error
                     :message "Test authorization error")
              nil)
          (lisp-blog.util.conditions:authorization-error () t))))

  (testing "signal-resource-not-found-error - リソース未検出エラーのシグナル"
    (ok (handler-case
            (progn
              (error 'lisp-blog.util.conditions:resource-not-found-error
                     :message "Test not found"
                     :resource-type "test"
                     :resource-id 999)
              nil)
          (lisp-blog.util.conditions:resource-not-found-error () t))))

  (testing "signal-resource-conflict-error - リソース競合エラーのシグナル"
    (ok (handler-case
            (progn
              (error 'lisp-blog.util.conditions:resource-conflict-error
                     :message "Test conflict"
                     :resource-type "test")
              nil)
          (lisp-blog.util.conditions:resource-conflict-error () t))))

  (testing "signal-business-logic-error - ビジネスロジックエラーのシグナル"
    (ok (handler-case
            (progn
              (error 'lisp-blog.util.conditions:business-logic-error
                     :code :test-business-error
                     :message "Test business error")
              nil)
          (lisp-blog.util.conditions:business-logic-error () t))))

  (testing "signal-system-error - システムエラーのシグナル"
    (ok (handler-case
            (progn
              (error 'lisp-blog.util.conditions:system-error
                     :message "Test system error")
              nil)
          (lisp-blog.util.conditions:system-error () t))))

;;; handler-caseを使ったエラーハンドリングテスト

  (testing "handler-case-validation-error - handler-caseでのバリデーションエラーキャッチ"
  (let ((caught nil)
        (message nil))
    (handler-case
        (error 'lisp-blog.util.conditions:validation-error
               :message "Test error"
               :field "test-field")
      (lisp-blog.util.conditions:validation-error (e)
        (setf caught t)
        (setf message (lisp-blog.util.conditions:error-message e))))
    (ok (eq t caught))
    (ok (string= "Test error" message))))

  (testing "handler-case-catch-parent-condition - 親条件でサブ条件をキャッチできること"
  (let ((caught nil))
    (handler-case
        (error 'lisp-blog.util.conditions:validation-error
               :message "Test error")
      ;; lisp-blog-errorで全てのサブエラーをキャッチできる
      (lisp-blog.util.conditions:lisp-blog-error (e)
        (setf caught t)))
    (ok (eq t caught))))

  (testing "handler-case-multiple-conditions - 複数の条件を個別にハンドリング"
  (let ((auth-caught nil)
        (val-caught nil))

    ;; 認証エラーのキャッチ
    (handler-case
        (error 'lisp-blog.util.conditions:authentication-error
               :code :auth-required
               :message "Auth required")
      (lisp-blog.util.conditions:authentication-error (e)
        (setf auth-caught t))
      (lisp-blog.util.conditions:validation-error (e)
        (setf val-caught t)))
    (ok (eq t auth-caught))
    (ok (eq nil val-caught))

    ;; バリデーションエラーのキャッチ
    (setf auth-caught nil
          val-caught nil)
    (handler-case
        (error 'lisp-blog.util.conditions:validation-error
               :message "Validation failed")
      (lisp-blog.util.conditions:authentication-error (e)
        (setf auth-caught t))
      (lisp-blog.util.conditions:validation-error (e)
        (setf val-caught t)))
    (ok (eq nil auth-caught))
    (ok (eq t val-caught)))))
