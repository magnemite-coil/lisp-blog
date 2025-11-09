(in-package :lisp-blog-test)

;;; 認証サービスのテストスイート（Rove版）

(deftest auth-service-tests
  ;;; バリデーションのテスト

  (testing "validate-username-valid: 有効なユーザー名"
    (ok (lisp-blog.service.auth:validate-username "user123"))
    (ok (lisp-blog.service.auth:validate-username "test_user"))
    (ok (lisp-blog.service.auth:validate-username "ABC"))
    (ok (lisp-blog.service.auth:validate-username "user_123_test")))

  (testing "validate-username-invalid-length: 無効な長さのユーザー名"
    ;; 2文字（短すぎる）
    (ok (not (lisp-blog.service.auth:validate-username "ab")))
    ;; 51文字（長すぎる）
    (ok (not (lisp-blog.service.auth:validate-username
              (make-string 51 :initial-element #\a)))))

  (testing "validate-username-invalid-characters: 無効な文字を含むユーザー名"
    (ok (not (lisp-blog.service.auth:validate-username "user-name")))  ; ハイフン
    (ok (not (lisp-blog.service.auth:validate-username "user.name")))  ; ドット
    (ok (not (lisp-blog.service.auth:validate-username "user name")))  ; スペース
    (ok (not (lisp-blog.service.auth:validate-username "user@name")))  ; @記号
    (ok (not (lisp-blog.service.auth:validate-username "ユーザー"))))  ; Unicode

  (testing "validate-password-valid: 有効なパスワード"
    (ok (lisp-blog.service.auth:validate-password "password"))
    (ok (lisp-blog.service.auth:validate-password "12345678"))
    (ok (lisp-blog.service.auth:validate-password "P@ssw0rd!"))
    (ok (lisp-blog.service.auth:validate-password (make-string 255 :initial-element #\x))))

  (testing "validate-password-invalid-length: 無効な長さのパスワード"
    ;; 7文字（短すぎる）
    (ok (not (lisp-blog.service.auth:validate-password "1234567")))
    ;; 256文字（長すぎる）
    (ok (not (lisp-blog.service.auth:validate-password
              (make-string 256 :initial-element #\a)))))

  ;;; ユーザー登録のテスト

  (testing "register-user-success: 正常なユーザー登録"
    (with-empty-db
      (let ((result (lisp-blog.service.auth:register-user "testuser" "password123")))
        (ok (not (null (getf result :user))))
        (ok (not (null (getf result :session-id))))
        ;; ユーザー情報の確認
        (let ((user (getf result :user)))
          (ok (string= "testuser" (lisp-blog.model.user:user-username user)))
          ;; パスワードはハッシュ化されている
          (ok (not (string= "password123" (lisp-blog.model.user:user-password user))))))))

  (testing "register-user-invalid-username: 無効なユーザー名での登録"
    (with-empty-db
      (ok (signals lisp-blog.util.conditions:validation-error
            (lisp-blog.service.auth:register-user "ab" "password123")))))

  (testing "register-user-invalid-password: 無効なパスワードでの登録"
    (with-empty-db
      (ok (signals lisp-blog.util.conditions:validation-error
            (lisp-blog.service.auth:register-user "testuser" "short")))))

  (testing "register-user-duplicate-username: 重複ユーザー名での登録"
    (with-empty-db
      ;; 1人目のユーザー登録
      (lisp-blog.service.auth:register-user "duplicate" "password123")
      ;; 2人目の登録（同じユーザー名）
      (ok (signals lisp-blog.util.conditions:resource-conflict-error
            (lisp-blog.service.auth:register-user "duplicate" "password456")))))

  (testing "register-user-session-creation: 登録時にセッションが作成される"
    (with-empty-db
      (let* ((result (lisp-blog.service.auth:register-user "sessiontest" "password123"))
             (session-id (getf result :session-id))
             (user-id (lisp-blog.model.user:user-id (getf result :user))))
        (ok (not (null session-id)))
        ;; セッションからユーザーIDを取得できる
        (ok (= user-id (lisp-blog.middleware.session:get-session-user-id session-id))))))

  ;;; ユーザー認証のテスト

  (testing "authenticate-user-success: 正常な認証（ログイン）"
    (with-empty-db
      ;; ユーザー登録
      (lisp-blog.service.auth:register-user "authtest" "password123")
      ;; 認証
      (let ((result (lisp-blog.service.auth:authenticate-user "authtest" "password123")))
        (ok (not (null (getf result :user))))
        (ok (not (null (getf result :session-id))))
        (ok (string= "authtest" (lisp-blog.model.user:user-username (getf result :user)))))))

  (testing "authenticate-user-wrong-password: 間違ったパスワードでの認証"
    (with-empty-db
      ;; ユーザー登録
      (lisp-blog.service.auth:register-user "authtest" "password123")
      ;; 間違ったパスワードで認証
      (ok (signals lisp-blog.util.conditions:authentication-error
            (lisp-blog.service.auth:authenticate-user "authtest" "wrongpassword")))))

  (testing "authenticate-user-nonexistent: 存在しないユーザーでの認証"
    (with-empty-db
      (ok (signals lisp-blog.util.conditions:authentication-error
            (lisp-blog.service.auth:authenticate-user "nonexistent" "password123")))))

  (testing "authenticate-user-session-creation: 認証時にセッションが作成される"
    (with-empty-db
      ;; ユーザー登録
      (lisp-blog.service.auth:register-user "sessiontest" "password123")
      ;; 認証
      (let* ((result (lisp-blog.service.auth:authenticate-user "sessiontest" "password123"))
             (session-id (getf result :session-id))
             (user-id (lisp-blog.model.user:user-id (getf result :user))))
        (ok (not (null session-id)))
        ;; セッションからユーザーIDを取得できる
        (ok (= user-id (lisp-blog.middleware.session:get-session-user-id session-id))))))

  (testing "authenticate-user-multiple-sessions: 複数回ログインで複数のセッションが作成される"
    (with-empty-db
      ;; ユーザー登録
      (lisp-blog.service.auth:register-user "multitest" "password123")
      ;; 1回目のログイン
      (let* ((result1 (lisp-blog.service.auth:authenticate-user "multitest" "password123"))
             (session-id1 (getf result1 :session-id))
             ;; 2回目のログイン
             (result2 (lisp-blog.service.auth:authenticate-user "multitest" "password123"))
             (session-id2 (getf result2 :session-id)))
        ;; 異なるセッションIDが生成される
        (ok (not (string= session-id1 session-id2)))
        ;; 両方のセッションが有効
        (ok (not (null (lisp-blog.middleware.session:get-session-user-id session-id1))))
        (ok (not (null (lisp-blog.middleware.session:get-session-user-id session-id2)))))))

  ;;; ユーザー取得のテスト

  (testing "get-user-by-id-success: IDでユーザーを取得"
    (with-empty-db
      (let* ((register-result (lisp-blog.service.auth:register-user "gettest" "password123"))
             (user (getf register-result :user))
             (user-id (lisp-blog.model.user:user-id user))
             (retrieved-user (lisp-blog.service.auth:get-user-by-id user-id)))
        (ok (not (null retrieved-user)))
        (ok (= user-id (lisp-blog.model.user:user-id retrieved-user)))
        (ok (string= "gettest" (lisp-blog.model.user:user-username retrieved-user))))))

  (testing "get-user-by-id-nonexistent: 存在しないIDでのユーザー取得"
    (with-empty-db
      (let ((user (lisp-blog.service.auth:get-user-by-id 99999)))
        (ok (null user)))))

  (testing "get-user-by-session-success: セッションIDでユーザーを取得"
    (with-empty-db
      (let* ((register-result (lisp-blog.service.auth:register-user "sessionget" "password123"))
             (session-id (getf register-result :session-id))
             (user (lisp-blog.service.auth:get-user-by-session session-id)))
        (ok (not (null user)))
        (ok (string= "sessionget" (lisp-blog.model.user:user-username user))))))

  (testing "get-user-by-session-invalid: 無効なセッションIDでのユーザー取得"
    (with-empty-db
      (let ((user (lisp-blog.service.auth:get-user-by-session "invalid-session-id")))
        (ok (null user)))))

  (testing "get-user-by-session-after-deletion: 削除されたセッションでのユーザー取得"
    (with-empty-db
      (let* ((register-result (lisp-blog.service.auth:register-user "deletetest" "password123"))
             (session-id (getf register-result :session-id)))
        ;; セッション削除
        (lisp-blog.middleware.session:delete-session session-id)
        ;; セッションからユーザーを取得（失敗するはず）
        (let ((user (lisp-blog.service.auth:get-user-by-session session-id)))
          (ok (null user))))))

  ;;; エッジケースのテスト

  (testing "register-user-max-length-username: 最大長（50文字）のユーザー名"
    (with-empty-db
      (let* ((long-username (make-string 50 :initial-element #\a))
             (result (lisp-blog.service.auth:register-user long-username "password123")))
        (ok (not (null (getf result :user))))
        (ok (not (null (getf result :session-id))))
        (ok (string= long-username
                     (lisp-blog.model.user:user-username (getf result :user)))))))

  (testing "register-user-min-length-username: 最小長（3文字）のユーザー名"
    (with-empty-db
      (let ((result (lisp-blog.service.auth:register-user "abc" "password123")))
        (ok (not (null (getf result :user))))
        (ok (not (null (getf result :session-id))))
        (ok (string= "abc"
                     (lisp-blog.model.user:user-username (getf result :user)))))))

  (testing "register-user-max-length-password: 最大長（255文字）のパスワード"
    (with-empty-db
      (let* ((long-password (make-string 255 :initial-element #\x))
             (result (lisp-blog.service.auth:register-user "longpassuser" long-password)))
        (ok (not (null (getf result :user))))
        (ok (not (null (getf result :session-id)))))))

  (testing "register-user-min-length-password: 最小長（8文字）のパスワード"
    (with-empty-db
      (let ((result (lisp-blog.service.auth:register-user "minpassuser" "12345678")))
        (ok (not (null (getf result :user))))
        (ok (not (null (getf result :session-id))))))))
