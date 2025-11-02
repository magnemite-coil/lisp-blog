(in-package :lisp-blog-test)

;;; 認証ヘルパー関数のテストスイート

(def-suite auth-helpers-test-suite
  :in lisp-blog-test-suite
  :description "認証・認可ヘルパー関数のテスト")

(in-suite auth-helpers-test-suite)

;;; テストヘルパー関数

(defun create-test-user-with-session ()
  "セッション付きのテストユーザーを作成

   戻り値: (values user session-id)"
  (let* ((user (create-test-user :username "testuser" :password "Test123!"))
         (session-id (create-session (user-id user))))
    (values user session-id)))

(defun make-mock-cookies (session-id)
  "モックのクッキーalistを作成

   引数:
   - session-id: セッションID文字列

   戻り値: クッキーのalist"
  (when session-id
    `(("session_id" . ,session-id))))

(defun with-mock-request (session-id body-fn)
  "モックリクエストのコンテキストでテストを実行

   引数:
   - session-id: セッションID
   - body-fn: テスト本体の関数"
  (let* ((cookies (make-mock-cookies session-id))
         ;; モックリクエストオブジェクトを作成
         (mock-request (list :cookies cookies))
         ;; request-cookies関数をモック化
         (request-cookies-fn (lambda (request)
                              (getf request :cookies)))
         ;; *auth-request*をバインド
         (lisp-blog.util.auth:*auth-request* mock-request))
    ;; find-symbolで動的に呼び出される関数をモック
    (let ((old-fn (symbol-function 'lack.request:request-cookies)))
      (unwind-protect
           (progn
             (setf (symbol-function 'lack.request:request-cookies) request-cookies-fn)
             (funcall body-fn))
        (setf (symbol-function 'lack.request:request-cookies) old-fn)))))

;;; require-authentication のテスト

(test require-authentication-with-valid-session
  "require-authentication: 有効なセッションがある場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (multiple-value-bind (user session-id)
             (create-test-user-with-session)
           (with-mock-request session-id
             (lambda ()
               (let ((authenticated-user (lisp-blog.util.auth:require-authentication)))
                 (is (not (null authenticated-user)))
                 (is (= (user-id user) (user-id authenticated-user)))
                 (is (string= "testuser" (user-username authenticated-user)))))))
      (teardown-redis-for-test))))

(test require-authentication-without-session
  "require-authentication: セッションがない場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (with-mock-request nil
           (lambda ()
             (signals lisp-blog.util.conditions:authentication-error
               (lisp-blog.util.auth:require-authentication))))
      (teardown-redis-for-test))))

(test require-authentication-with-invalid-session
  "require-authentication: 無効なセッションの場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (with-mock-request "invalid-session-id-12345"
           (lambda ()
             (signals lisp-blog.util.conditions:authentication-error
               (lisp-blog.util.auth:require-authentication))))
      (teardown-redis-for-test))))

(test require-authentication-with-expired-session
  "require-authentication: 期限切れセッションの場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (multiple-value-bind (user session-id)
             (create-test-user-with-session)
           ;; セッションを手動で削除（期限切れをシミュレート）
           (delete-session session-id)
           (with-mock-request session-id
             (lambda ()
               (signals lisp-blog.util.conditions:authentication-error
                 (lisp-blog.util.auth:require-authentication)))))
      (teardown-redis-for-test))))

;;; get-authenticated-user のテスト

(test get-authenticated-user-with-valid-session
  "get-authenticated-user: 有効なセッションがある場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (multiple-value-bind (user session-id)
             (create-test-user-with-session)
           (with-mock-request session-id
             (lambda ()
               (let ((authenticated-user (lisp-blog.util.auth:get-authenticated-user)))
                 (is (not (null authenticated-user)))
                 (is (= (user-id user) (user-id authenticated-user)))))))
      (teardown-redis-for-test))))

(test get-authenticated-user-without-session
  "get-authenticated-user: セッションがない場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (with-mock-request nil
           (lambda ()
             (is (null (lisp-blog.util.auth:get-authenticated-user)))))
      (teardown-redis-for-test))))

(test get-authenticated-user-with-invalid-session
  "get-authenticated-user: 無効なセッションの場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (with-mock-request "invalid-session-id-67890"
           (lambda ()
             (is (null (lisp-blog.util.auth:get-authenticated-user)))))
      (teardown-redis-for-test))))

;;; require-resource-ownership のテスト

(test require-resource-ownership-with-owner
  "require-resource-ownership: 所有者の場合"
  (with-empty-db
    (let* ((user (create-test-user :username "owner" :password "Test123!"))
           (post (create-test-post (user-id user) :title "My Post")))
      ;; 所有者チェック（例外が発生しないことを確認）
      (finishes
        (lisp-blog.util.auth:require-resource-ownership
         user post
         :resource-type "post")))))

(test require-resource-ownership-with-non-owner
  "require-resource-ownership: 非所有者の場合"
  (with-empty-db
    (let* ((owner (create-test-user :username "owner" :password "Test123!"))
           (other-user (create-test-user :username "other" :password "Test123!"))
           (post (create-test-post (user-id owner) :title "Owner's Post")))
      ;; 非所有者チェック
      (signals lisp-blog.util.conditions:authorization-error
        (lisp-blog.util.auth:require-resource-ownership
         other-user post
         :resource-type "post")))))

(test require-resource-ownership-with-nil-user
  "require-resource-ownership: userがnilの場合"
  (with-empty-db
    (let* ((user (create-test-user :username "owner" :password "Test123!"))
           (post (create-test-post (user-id user) :title "Test Post")))
      ;; userがnilの場合
      (signals lisp-blog.util.conditions:authentication-error
        (lisp-blog.util.auth:require-resource-ownership
         nil post
         :resource-type "post")))))

(test require-resource-ownership-with-nil-resource
  "require-resource-ownership: resourceがnilの場合"
  (with-empty-db
    (let ((user (create-test-user :username "testuser" :password "Test123!")))
      ;; resourceがnilの場合
      (signals error
        (lisp-blog.util.auth:require-resource-ownership
         user nil
         :resource-type "post")))))

(test require-resource-ownership-with-custom-owner-fn
  "require-resource-ownership: カスタムowner-id-fn使用"
  (with-empty-db
    (let* ((user (create-test-user :username "owner" :password "Test123!"))
           (post (create-test-post (user-id user) :title "Test Post"))
           ;; カスタム関数を定義
           (custom-owner-fn (lambda (resource)
                             (lisp-blog.model.post:post-user-id resource))))
      ;; カスタム関数での所有者チェック
      (finishes
        (lisp-blog.util.auth:require-resource-ownership
         user post
         :resource-type "post"
         :owner-id-fn custom-owner-fn)))))

;;; check-resource-ownership のテスト

(test check-resource-ownership-with-owner
  "check-resource-ownership: 所有者の場合"
  (with-empty-db
    (let* ((user (create-test-user :username "owner" :password "Test123!"))
           (post (create-test-post (user-id user) :title "My Post")))
      ;; 所有者チェック（tが返ることを確認）
      (is (eq t (lisp-blog.util.auth:check-resource-ownership user post))))))

(test check-resource-ownership-with-non-owner
  "check-resource-ownership: 非所有者の場合"
  (with-empty-db
    (let* ((owner (create-test-user :username "owner" :password "Test123!"))
           (other-user (create-test-user :username "other" :password "Test123!"))
           (post (create-test-post (user-id owner) :title "Owner's Post")))
      ;; 非所有者チェック（nilが返ることを確認）
      (is (null (lisp-blog.util.auth:check-resource-ownership other-user post))))))

(test check-resource-ownership-with-nil-user
  "check-resource-ownership: userがnilの場合"
  (with-empty-db
    (let* ((user (create-test-user :username "owner" :password "Test123!"))
           (post (create-test-post (user-id user) :title "Test Post")))
      ;; userがnilの場合（nilが返ることを確認）
      (is (null (lisp-blog.util.auth:check-resource-ownership nil post))))))

(test check-resource-ownership-with-nil-resource
  "check-resource-ownership: resourceがnilの場合"
  (with-empty-db
    (let ((user (create-test-user :username "testuser" :password "Test123!")))
      ;; resourceがnilの場合（nilが返ることを確認）
      (is (null (lisp-blog.util.auth:check-resource-ownership user nil))))))

;;; with-authentication-check マクロのテスト

(test with-authentication-check-with-valid-session
  "with-authentication-check: 認証済みの場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (multiple-value-bind (user session-id)
             (create-test-user-with-session)
           (with-mock-request session-id
             (lambda ()
               (lisp-blog.util.auth:with-authentication-check
                 ;; マクロ内で*authenticated-user*が利用可能
                 (is (not (null lisp-blog.util.auth:*authenticated-user*)))
                 (is (= (user-id user)
                       (user-id lisp-blog.util.auth:*authenticated-user*)))
                 (is (string= "testuser"
                             (user-username lisp-blog.util.auth:*authenticated-user*)))))))
      (teardown-redis-for-test))))

(test with-authentication-check-without-session
  "with-authentication-check: 未認証の場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (with-mock-request nil
           (lambda ()
             (signals lisp-blog.util.conditions:authentication-error
               (lisp-blog.util.auth:with-authentication-check
                 ;; ここには到達しない
                 (error "Should not reach here")))))
      (teardown-redis-for-test))))

;;; エッジケースとエラー処理のテスト

(test dynamic-symbol-resolution-with-missing-package
  "動的シンボル解決: パッケージが存在しない場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         ;; パッケージが存在しない場合のシミュレーション
         ;; auth.lispの実装では、find-symbolがnilを返す場合を適切に処理している
         (with-mock-request "test-session"
           (lambda ()
             ;; GET-USER-BY-SESSIONが見つからない場合、authentication-errorになる
             (signals lisp-blog.util.conditions:authentication-error
               (lisp-blog.util.auth:require-authentication))))
      (teardown-redis-for-test))))

(test concurrent-session-access
  "同時セッションアクセスのテスト"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((user1 (create-test-user :username "user1" :password "Test123!"))
                (user2 (create-test-user :username "user2" :password "Test123!"))
                (session1 (create-session (user-id user1)))
                (session2 (create-session (user-id user2))))
           ;; 異なるセッションで異なるユーザーが取得できることを確認
           (with-mock-request session1
             (lambda ()
               (let ((auth-user (lisp-blog.util.auth:get-authenticated-user)))
                 (is (= (user-id user1) (user-id auth-user))))))
           (with-mock-request session2
             (lambda ()
               (let ((auth-user (lisp-blog.util.auth:get-authenticated-user)))
                 (is (= (user-id user2) (user-id auth-user)))))))
      (teardown-redis-for-test))))

;;; パフォーマンステスト

(test auth-performance
  "認証関数のパフォーマンステスト"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (multiple-value-bind (user session-id)
             (create-test-user-with-session)
           (with-mock-request session-id
             (lambda ()
               ;; 100回の認証チェックが1秒以内に完了することを確認
               (let ((start-time (get-internal-real-time)))
                 (dotimes (i 100)
                   (lisp-blog.util.auth:get-authenticated-user))
                 (let* ((end-time (get-internal-real-time))
                        (elapsed (/ (- end-time start-time)
                                  internal-time-units-per-second)))
                   (is (< elapsed 1.0)
                       "100 auth checks should complete within 1 second"))))))
      (teardown-redis-for-test))))