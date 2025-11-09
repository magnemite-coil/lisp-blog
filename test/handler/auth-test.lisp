(in-package :lisp-blog-test)

;;; 認証ハンドラーのテストスイート

(deftest auth-handler-tests
  ;;; JSON変換関数のテスト

  (testing "user-to-json-conversion: userオブジェクトをJSON用plistに変換"
    (with-empty-db
      (let* ((user (create-test-user :username "jsontest"))
             (json-data (lisp-blog.handler.auth::user-to-json user)))
        (ok (= (lisp-blog.model.user:user-id user) (getf json-data :|id|)))
        (ok (string= "jsontest" (getf json-data :|username|)))
        (ok (not (null (getf json-data :|created_at|)))))))

  (testing "set-session-cookie-format: セッションCookieの形式確認"
    (let ((cookie-str (lisp-blog.handler.auth::set-session-cookie "test-session-id-123")))
      ;; session_id が含まれる
      (ok (search "session_id=test-session-id-123" cookie-str))
      ;; セキュリティ属性が含まれる
      (ok (search "HttpOnly" cookie-str))
      (ok (search "SameSite=Lax" cookie-str))
      (ok (search "Path=/" cookie-str))
      ;; Max-Age が含まれる（7日間 = 604800秒）
      (ok (search "Max-Age=604800" cookie-str))))

  (testing "get-session-id-from-cookies-success: CookieからセッションIDを取得"
    (let ((cookies '(("session_id" . "abc123")
                     ("other_cookie" . "value"))))
      (ok (string= "abc123" (lisp-blog.handler.auth::get-session-id-from-cookies cookies)))))

  (testing "get-session-id-from-cookies-not-found: セッションIDがCookieに存在しない"
    (let ((cookies '(("other_cookie" . "value"))))
      (ok (null (lisp-blog.handler.auth::get-session-id-from-cookies cookies)))))

  (testing "get-session-id-from-cookies-empty: 空のCookie"
    (ok (null (lisp-blog.handler.auth::get-session-id-from-cookies '()))))

  ;;; 統合的な動作確認テスト
  ;;; 注: 実際のHTTPリクエストではなく、サービス層の動作を確認

  (testing "register-flow-complete: ユーザー登録の完全なフロー確認"
    (with-empty-db
      ;; 登録サービスを呼び出し
      (let ((result (lisp-blog.service.auth:register-user "flowtest" "password123")))
        ;; 成功確認（戻り値に:successキーは無い）
        (let* ((user (getf result :user))
               (session-id (getf result :session-id))
               ;; JSON変換
               (json-data (lisp-blog.handler.auth::user-to-json user))
               ;; Cookie生成
               (cookie (lisp-blog.handler.auth::set-session-cookie session-id)))
          ;; JSON データ確認
          (ok (not (null (getf json-data :|id|))))
          (ok (string= "flowtest" (getf json-data :|username|)))
          ;; Cookie確認
          (ok (search session-id cookie))
          ;; セッションからユーザー取得可能
          (let ((retrieved-user (lisp-blog.service.auth:get-user-by-session session-id)))
            (ok (not (null retrieved-user)))
            (ok (string= "flowtest" (lisp-blog.model.user:user-username retrieved-user))))))))

  (testing "login-flow-complete: ログインの完全なフロー確認"
    (with-empty-db
      ;; まず登録
      (lisp-blog.service.auth:register-user "loginflow" "password123")
      ;; ログイン
      (let ((result (lisp-blog.service.auth:authenticate-user "loginflow" "password123")))
        ;; 成功確認（戻り値に:successキーは無い）
        (let* ((user (getf result :user))
               (session-id (getf result :session-id))
               (json-data (lisp-blog.handler.auth::user-to-json user))
               (cookie (lisp-blog.handler.auth::set-session-cookie session-id)))
          ;; JSON データ確認
          (ok (string= "loginflow" (getf json-data :|username|)))
          ;; Cookie確認
          (ok (search session-id cookie))))))

  (testing "logout-flow-complete: ログアウトの完全なフロー確認"
    (with-empty-db
      ;; 登録
      (let* ((register-result (lisp-blog.service.auth:register-user "logoutflow" "password123"))
             (session-id (getf register-result :session-id)))
        ;; ログアウト前: セッションからユーザー取得可能
        (ok (not (null (lisp-blog.service.auth:get-user-by-session session-id))))
        ;; ログアウト
        (lisp-blog.middleware.session:delete-session session-id)
        ;; ログアウト後: セッションからユーザー取得不可
        (ok (null (lisp-blog.service.auth:get-user-by-session session-id))))))

  (testing "me-flow-complete: 現在のユーザー情報取得フロー確認"
    (with-empty-db
      (let* ((register-result (lisp-blog.service.auth:register-user "meflow" "password123"))
             (user (getf register-result :user))
             (session-id (getf register-result :session-id))
             ;; セッションからユーザー取得
             (retrieved-user (lisp-blog.service.auth:get-user-by-session session-id))
             ;; JSON変換
             (json-data (lisp-blog.handler.auth::user-to-json retrieved-user)))
        ;; ユーザー情報確認
        (ok (not (null retrieved-user)))
        (ok (string= "meflow" (getf json-data :|username|)))
        (ok (= (lisp-blog.model.user:user-id user)
               (getf json-data :|id|))))))

  ;;; エラーハンドリングのテスト

  ;;; パラメータ検証テスト（Phase 2-1: 優先度1）

  (testing "register-handler-missing-username: usernameが未指定の場合はvalidation-error"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user nil "password123")
                nil)
            (lisp-blog.util.conditions:validation-error () t)))))

  (testing "register-handler-missing-password: passwordが未指定の場合はvalidation-error"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user "testuser" nil)
                nil)
            (lisp-blog.util.conditions:validation-error () t)))))

  (testing "register-handler-missing-both: usernameとpasswordが両方未指定の場合はvalidation-error"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user nil nil)
                nil)
            (lisp-blog.util.conditions:validation-error () t)))))

  (testing "login-handler-missing-username: usernameが未指定の場合はauthentication-error"
    (with-empty-db
      ;; usernameなしでログイン試行（nilはfind-daoで見つからずauthentication-error）
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:authenticate-user nil "password123")
                nil)
            (lisp-blog.util.conditions:authentication-error () t)))))

  (testing "login-handler-missing-password: passwordが未指定の場合は型エラーまたはauthentication-error"
    (with-empty-db
      ;; ユーザーを事前に登録
      (lisp-blog.service.auth:register-user "existing" "password123")
      ;; passwordなしでログイン試行（verify-passwordでエラー）
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:authenticate-user "existing" nil)
                nil)
            (error () t)))))

  (testing "register-flow-duplicate-username: 重複ユーザー名でのエラー"
    (with-empty-db
      ;; 1人目登録
      (lisp-blog.service.auth:register-user "duplicate" "password123")
      ;; 2人目登録（同じユーザー名） - Conditionを投げる
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user "duplicate" "password456")
                nil)
            (lisp-blog.util.conditions:resource-conflict-error () t)))))

  ;;; 入力検証テスト（Phase 2-1: 優先度2）

  (testing "register-handler-empty-username: usernameが空文字列の場合はvalidation-error"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user "" "password123")
                nil)
            (lisp-blog.util.conditions:validation-error () t)))))

  (testing "register-handler-empty-password: passwordが空文字列の場合はvalidation-error"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user "testuser" "")
                nil)
            (lisp-blog.util.conditions:validation-error () t)))))

  (testing "register-handler-username-too-short: usernameが3文字未満の場合はvalidation-error"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user "ab" "password123")
                nil)
            (lisp-blog.util.conditions:validation-error () t)))))

  (testing "register-handler-username-too-long: usernameが50文字超の場合はvalidation-error"
    (with-empty-db
      (let ((long-username (make-string 51 :initial-element #\a)))
        (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user long-username "password123")
                nil)
            (lisp-blog.util.conditions:validation-error () t))))))

  (testing "register-handler-password-too-short: passwordが8文字未満の場合はvalidation-error"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user "testuser" "pass123")
                nil)
            (lisp-blog.util.conditions:validation-error () t)))))

  (testing "register-handler-invalid-username-chars: usernameに無効な文字が含まれる場合はvalidation-error"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:register-user "test@user" "password123")
                nil)
            (lisp-blog.util.conditions:validation-error () t)))))

  (testing "login-handler-empty-username: usernameが空文字列の場合はauthentication-error"
    (with-empty-db
      ;; 空文字列のusernameはfind-daoで見つからずauthentication-error
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:authenticate-user "" "password123")
                nil)
            (lisp-blog.util.conditions:authentication-error () t)))))

  (testing "login-handler-empty-password: passwordが空文字列の場合はauthentication-error"
    (with-empty-db
      ;; ユーザーを事前に登録
      (lisp-blog.service.auth:register-user "testuser" "password123")
      ;; 空文字列のパスワードはverify-passwordで失敗しauthentication-error
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:authenticate-user "testuser" "")
                nil)
            (lisp-blog.util.conditions:authentication-error () t)))))

  (testing "login-flow-invalid-credentials: 無効な認証情報でのエラー"
    (with-empty-db
      ;; ユーザー登録
      (lisp-blog.service.auth:register-user "credtest" "password123")
      ;; 間違ったパスワードでログイン - Conditionを投げる
      (ok (handler-case
              (progn
                (lisp-blog.service.auth:authenticate-user "credtest" "wrongpassword")
                nil)
            (lisp-blog.util.conditions:authentication-error () t)))))

  ;;; セッション管理テスト（Phase 2-1: 優先度3）

  (testing "me-handler-no-session-cookie: セッションCookieが存在しない場合はnilを返す"
    (with-empty-db
      ;; セッションIDなし（Cookieなし）でユーザー取得
      (let ((user (lisp-blog.service.auth:get-user-by-session nil)))
        (ok (null user)))))

  (testing "logout-handler-invalid-session: 無効なセッションIDでログアウトしてもエラーにならない"
    (with-empty-db
      ;; 無効なセッションIDでログアウト（エラーを起こさない）
      (ok (handler-case
              (progn
                (lisp-blog.middleware.session:delete-session "nonexistent-session-id")
                t)
            (error () nil)))))

  (testing "me-flow-invalid-session: 無効なセッションでのエラー"
    (with-empty-db
      ;; 無効なセッションIDでユーザー取得
      (let ((user (lisp-blog.service.auth:get-user-by-session "invalid-session-id")))
        (ok (null user)))))

  ;;; Cookie処理のエッジケース

  (testing "cookie-multiple-cookies: 複数のCookieが存在する場合"
    (let ((cookies '(("csrf_token" . "token123")
                     ("session_id" . "my-session")
                     ("preferences" . "dark-mode"))))
      (ok (string= "my-session" (lisp-blog.handler.auth::get-session-id-from-cookies cookies)))))

  (testing "cookie-special-characters: 特殊文字を含むセッションID"
    (let ((session-id "session-123_abc-xyz"))
      (let ((cookie (lisp-blog.handler.auth::set-session-cookie session-id)))
        (ok (search session-id cookie)))))

  (testing "user-to-json-timestamp-format: タイムスタンプのフォーマット確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (json-data (lisp-blog.handler.auth::user-to-json user))
             (created-at-str (getf json-data :|created_at|)))
        ;; タイムスタンプが文字列として変換されている
        (ok (stringp created-at-str))
        ;; 空でない
        (ok (> (length created-at-str) 0))))))
