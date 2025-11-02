(in-package :cl-user)
(defpackage lisp-blog-test.util.auth
  (:use :cl :fiveam)
  (:import-from :lisp-blog.util.auth
                :require-authentication
                :get-authenticated-user
                :require-resource-ownership
                :check-resource-ownership
                :with-authentication-check
                :*auth-request*)
  (:import-from :lisp-blog.util.conditions
                :authentication-error
                :authorization-error)
  (:import-from :lisp-blog.service.auth
                :register-user
                :authenticate-user)
  (:import-from :lisp-blog.service.post
                :create-post
                :get-post-by-id)
  (:import-from :lisp-blog.model.user
                :user-id
                :user-username)
  (:import-from :lisp-blog.model.post
                :post-id
                :post-user-id)
  (:import-from :lisp-blog.middleware.session
                :create-session
                :delete-session)
  (:import-from :lisp-blog.db
                :connect-db
                :disconnect-db)
  (:import-from :lisp-blog.config
                :*test-database*)
  (:import-from :mito
                :connect-toplevel
                :disconnect-toplevel))
(in-package :lisp-blog-test.util.auth)

;;; テストスイート定義

(def-suite auth-helpers-test
  :description "認証・認可ヘルパー関数のテスト")

(in-suite auth-helpers-test)

;;; テストユーティリティ

(defun %with-test-db (test-fn)
  "テスト用DBでテスト実行"
  (connect-db)
  (unwind-protect
       (progn
         ;; テーブルを確実に作成
         (mito:ensure-table-exists 'lisp-blog.model.user:user)
         (mito:ensure-table-exists 'lisp-blog.model.post:post)
         ;; 既存データをクリーンアップ
         (mito:execute-sql "TRUNCATE TABLE post CASCADE")
         (mito:execute-sql "TRUNCATE TABLE \"user\" CASCADE")
         (funcall test-fn))
    (disconnect-db)))

(defmacro with-test-db (&body body)
  "テスト用DBでテストを実行するマクロ"
  `(%with-test-db (lambda () ,@body)))

(defun %with-test-redis (test-fn)
  "テスト用Redisでテスト実行"
  (lisp-blog.middleware.session:connect-redis)
  (unwind-protect
       (progn
         ;; テストキーをクリーンアップ
         (let* ((red-keys-fn (find-symbol "RED-KEYS" "REDIS"))
                (red-del-fn (find-symbol "RED-DEL" "REDIS"))
                (keys (when red-keys-fn (funcall red-keys-fn "session:*"))))
           (when (and keys red-del-fn)
             (apply red-del-fn keys)))
         (funcall test-fn))
    (lisp-blog.middleware.session:disconnect-redis)))

(defmacro with-test-redis (&body body)
  "テスト用Redisでテストを実行するマクロ"
  `(%with-test-redis (lambda () ,@body)))

;;; ヘルパー関数

(defun make-mock-request (&key cookies)
  "テスト用のモックリクエストオブジェクトを作成

   引数:
   - cookies: クッキーのalist

   戻り値: モックリクエストオブジェクト"
  (list :cookies cookies))

(defun mock-request-cookies (request)
  "モックリクエストからクッキーを取得

   引数:
   - request: モックリクエストオブジェクト

   戻り値: クッキーのalist"
  (getf request :cookies))

;;; 認証関数のテスト

(test require-authentication-with-valid-session
  "require-authentication: 有効なセッションがある場合"
  (with-test-db
    (with-test-redis
      ;; テストユーザー作成
      (let* ((user (register-user "testuser" "Test123!"))
             (session-id (create-session (user-id user)))
             ;; モックリクエストを設定
             (*auth-request* (make-mock-request
                        :cookies `(("session_id" . ,session-id)))))
        ;; request-cookies関数をモック
        (let ((lack.request:*request-cookies-fn* #'mock-request-cookies))
          ;; 認証成功を確認
          (let ((authenticated-user (require-authentication)))
            (is (not (null authenticated-user)))
            (is (= (user-id user) (user-id authenticated-user)))
            (is (string= "testuser" (user-username authenticated-user)))))))))

(test require-authentication-without-session
  "require-authentication: セッションがない場合"
  (with-test-db
    (with-test-redis
      ;; セッションなしのリクエスト
      (let ((*auth-request* (make-mock-request :cookies nil)))
        (let ((lack.request:*request-cookies-fn* #'mock-request-cookies))
          ;; authentication-errorがシグナルされることを確認
          (signals authentication-error
            (require-authentication)))))))

(test require-authentication-with-invalid-session
  "require-authentication: 無効なセッションの場合"
  (with-test-db
    (with-test-redis
      ;; 無効なセッションIDのリクエスト
      (let ((*auth-request* (make-mock-request
                        :cookies '(("session_id" . "invalid-session-id")))))
        (let ((lack.request:*request-cookies-fn* #'mock-request-cookies))
          ;; authentication-errorがシグナルされることを確認
          (signals authentication-error
            (require-authentication)))))))

(test get-authenticated-user-with-valid-session
  "get-authenticated-user: 有効なセッションがある場合"
  (with-test-db
    (with-test-redis
      ;; テストユーザー作成
      (let* ((user (register-user "testuser" "Test123!"))
             (session-id (create-session (user-id user)))
             (*auth-request* (make-mock-request
                        :cookies `(("session_id" . ,session-id)))))
        (let ((lack.request:*request-cookies-fn* #'mock-request-cookies))
          ;; ユーザーオブジェクトが返ることを確認
          (let ((authenticated-user (get-authenticated-user)))
            (is (not (null authenticated-user)))
            (is (= (user-id user) (user-id authenticated-user)))))))))

(test get-authenticated-user-without-session
  "get-authenticated-user: セッションがない場合"
  (with-test-db
    (with-test-redis
      ;; セッションなしのリクエスト
      (let ((*auth-request* (make-mock-request :cookies nil)))
        (let ((lack.request:*request-cookies-fn* #'mock-request-cookies))
          ;; nilが返ることを確認
          (is (null (get-authenticated-user))))))))

;;; 認可関数のテスト

(test require-resource-ownership-with-owner
  "require-resource-ownership: 所有者の場合"
  (with-test-db
    (with-test-redis
      ;; テストデータ作成
      (let* ((user (register-user "owner" "Test123!"))
             (post (create-post (user-id user) "Test Post" "Content" "draft")))
        ;; 所有者チェック（例外が発生しないことを確認）
        (finishes
          (require-resource-ownership user post :resource-type "post"))))))

(test require-resource-ownership-with-non-owner
  "require-resource-ownership: 非所有者の場合"
  (with-test-db
    (with-test-redis
      ;; テストデータ作成
      (let* ((owner (register-user "owner" "Test123!"))
             (other-user (register-user "other" "Test123!"))
             (post (create-post (user-id owner) "Test Post" "Content" "draft")))
        ;; 非所有者チェック（authorization-errorがシグナルされることを確認）
        (signals authorization-error
          (require-resource-ownership other-user post :resource-type "post"))))))

(test require-resource-ownership-with-nil-user
  "require-resource-ownership: userがnilの場合"
  (with-test-db
    (with-test-redis
      (let* ((user (register-user "owner" "Test123!"))
             (post (create-post (user-id user) "Test Post" "Content" "draft")))
        ;; userがnilの場合はauthentication-errorがシグナルされる
        (signals authentication-error
          (require-resource-ownership nil post :resource-type "post"))))))

(test require-resource-ownership-with-nil-resource
  "require-resource-ownership: resourceがnilの場合"
  (with-test-db
    (with-test-redis
      (let ((user (register-user "testuser" "Test123!")))
        ;; resourceがnilの場合はエラー
        (signals error
          (require-resource-ownership user nil :resource-type "post"))))))

(test check-resource-ownership-with-owner
  "check-resource-ownership: 所有者の場合"
  (with-test-db
    (with-test-redis
      ;; テストデータ作成
      (let* ((user (register-user "owner" "Test123!"))
             (post (create-post (user-id user) "Test Post" "Content" "draft")))
        ;; 所有者チェック（tが返ることを確認）
        (is (eq t (check-resource-ownership user post)))))))

(test check-resource-ownership-with-non-owner
  "check-resource-ownership: 非所有者の場合"
  (with-test-db
    (with-test-redis
      ;; テストデータ作成
      (let* ((owner (register-user "owner" "Test123!"))
             (other-user (register-user "other" "Test123!"))
             (post (create-post (user-id owner) "Test Post" "Content" "draft")))
        ;; 非所有者チェック（nilが返ることを確認）
        (is (null (check-resource-ownership other-user post)))))))

(test check-resource-ownership-with-nil-user
  "check-resource-ownership: userがnilの場合"
  (with-test-db
    (with-test-redis
      (let* ((user (register-user "owner" "Test123!"))
             (post (create-post (user-id user) "Test Post" "Content" "draft")))
        ;; userがnilの場合はnilが返る
        (is (null (check-resource-ownership nil post)))))))

(test check-resource-ownership-with-nil-resource
  "check-resource-ownership: resourceがnilの場合"
  (with-test-db
    (with-test-redis
      (let ((user (register-user "testuser" "Test123!")))
        ;; resourceがnilの場合はnilが返る
        (is (null (check-resource-ownership user nil)))))))

;;; マクロのテスト

(test with-authentication-check-macro
  "with-authentication-check: 認証済みユーザーがスコープに導入される"
  (with-test-db
    (with-test-redis
      ;; テストユーザー作成
      (let* ((user (register-user "testuser" "Test123!"))
             (session-id (create-session (user-id user)))
             (*auth-request* (make-mock-request
                        :cookies `(("session_id" . ,session-id)))))
        (let ((lack.request:*request-cookies-fn* #'mock-request-cookies))
          ;; マクロ内で*authenticated-user*が利用可能
          (with-authentication-check
            (is (not (null lisp-blog.util.auth:*authenticated-user*)))
            (is (= (user-id user)
                   (user-id lisp-blog.util.auth:*authenticated-user*)))
            (is (string= "testuser"
                        (user-username lisp-blog.util.auth:*authenticated-user*)))))))))

(test with-authentication-check-macro-without-session
  "with-authentication-check: セッションがない場合"
  (with-test-db
    (with-test-redis
      ;; セッションなしのリクエスト
      (let ((*auth-request* (make-mock-request :cookies nil)))
        (let ((lack.request:*request-cookies-fn* #'mock-request-cookies))
          ;; authentication-errorがシグナルされることを確認
          (signals authentication-error
            (with-authentication-check
              ;; ここには到達しない
              (format t "Should not reach here"))))))))