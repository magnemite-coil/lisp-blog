(in-package :lisp-blog-test)

;;; OAuth認証ハンドラーのテストスイート

(def-suite oauth-handler-tests
  :in lisp-blog-test-suite
  :description "OAuth認証ハンドラーのテスト")

(in-suite oauth-handler-tests)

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

;;; A. get-query-param関数のテスト

(test get-query-param-basic
  "正常系: クエリパラメータから値を取得"
  (let ((params '(("code" . "auth-code-123")
                  ("state" . "state-xyz")
                  ("error" . "access_denied"))))
    (is (string= "auth-code-123" (lisp-blog.handler.oauth::get-query-param params "code")))
    (is (string= "state-xyz" (lisp-blog.handler.oauth::get-query-param params "state")))
    (is (string= "access_denied" (lisp-blog.handler.oauth::get-query-param params "error")))))

(test get-query-param-nonexistent
  "正常系: 存在しないキー"
  (let ((params '(("code" . "auth-code"))))
    (is (null (lisp-blog.handler.oauth::get-query-param params "nonexistent")))))

(test get-query-param-empty-params
  "エッジケース: 空のパラメータ"
  (is (null (lisp-blog.handler.oauth::get-query-param '() "code"))))

(test get-query-param-nil-params
  "エッジケース: nilパラメータ"
  (is (null (lisp-blog.handler.oauth::get-query-param nil "code"))))

;;; B. set-oauth-state関数のテスト

(test set-oauth-state-basic
  "正常系: stateをRedisに保存"
  (setup-redis-for-test)
  (unwind-protect
       (progn
         (lisp-blog.handler.oauth::set-oauth-state "test-state-123")
         (let ((key (lisp-blog.handler.oauth::oauth-state-key "test-state-123")))
           (is (not (null (redis:red-get key))))
           (is (string= "1" (redis:red-get key)))
           ;; TTLが約600秒（10分）であることを確認
           (let ((ttl (redis:red-ttl key)))
             (is (>= ttl 590))
             (is (<= ttl 600)))))
    (teardown-redis-for-test)))

(test set-oauth-state-overwrite
  "正常系: 同じstateを再保存（TTLリセット）"
  (setup-redis-for-test)
  (unwind-protect
       (progn
         (lisp-blog.handler.oauth::set-oauth-state "duplicate-state")
         ;; 2秒待機
         (sleep 2)
         ;; 再保存
         (lisp-blog.handler.oauth::set-oauth-state "duplicate-state")
         (let ((key (lisp-blog.handler.oauth::oauth-state-key "duplicate-state")))
           ;; TTLが約600秒（リセットされている）
           (let ((ttl (redis:red-ttl key)))
             (is (>= ttl 590))
             (is (<= ttl 600)))))
    (teardown-redis-for-test)))

(test set-oauth-state-multiple
  "正常系: 複数のstateを保存"
  (setup-redis-for-test)
  (unwind-protect
       (progn
         (lisp-blog.handler.oauth::set-oauth-state "state-1")
         (lisp-blog.handler.oauth::set-oauth-state "state-2")
         (lisp-blog.handler.oauth::set-oauth-state "state-3")
         (is (not (null (redis:red-get (lisp-blog.handler.oauth::oauth-state-key "state-1")))))
         (is (not (null (redis:red-get (lisp-blog.handler.oauth::oauth-state-key "state-2")))))
         (is (not (null (redis:red-get (lisp-blog.handler.oauth::oauth-state-key "state-3"))))))
    (teardown-redis-for-test)))

;;; C. verify-oauth-state関数のテスト

(test verify-oauth-state-valid
  "正常系: 有効なstateの検証"
  (setup-redis-for-test)
  (unwind-protect
       (progn
         (lisp-blog.handler.oauth::set-oauth-state "valid-state")
         (is (lisp-blog.handler.oauth::verify-oauth-state "valid-state")))
    (teardown-redis-for-test)))

(test verify-oauth-state-invalid
  "正常系: 無効なstateの検証"
  (setup-redis-for-test)
  (unwind-protect
       (is (not (lisp-blog.handler.oauth::verify-oauth-state "invalid-state")))
    (teardown-redis-for-test)))

(test verify-oauth-state-after-delete
  "正常系: 削除後のstate検証"
  (setup-redis-for-test)
  (unwind-protect
       (progn
         (lisp-blog.handler.oauth::set-oauth-state "delete-me")
         (is (lisp-blog.handler.oauth::verify-oauth-state "delete-me"))
         (lisp-blog.handler.oauth::delete-oauth-state "delete-me")
         (is (not (lisp-blog.handler.oauth::verify-oauth-state "delete-me"))))
    (teardown-redis-for-test)))

(test verify-oauth-state-nil
  "異常系: nilの検証"
  (setup-redis-for-test)
  (unwind-protect
       (is (not (lisp-blog.handler.oauth::verify-oauth-state nil)))
    (teardown-redis-for-test)))

(test verify-oauth-state-empty-string
  "エッジケース: 空文字列の検証"
  (setup-redis-for-test)
  (unwind-protect
       (is (not (lisp-blog.handler.oauth::verify-oauth-state "")))
    (teardown-redis-for-test)))

(test verify-oauth-state-expired
  "正常系: 期限切れstateの検証"
  (setup-redis-for-test)
  (unwind-protect
       (progn
         (lisp-blog.handler.oauth::set-oauth-state "expire-me")
         ;; TTLを強制的に0に設定（期限切れシミュレーション）
         (redis:red-expire (lisp-blog.handler.oauth::oauth-state-key "expire-me") 0)
         ;; 1秒待機して期限切れを確実にする
         (sleep 1)
         (is (not (lisp-blog.handler.oauth::verify-oauth-state "expire-me"))))
    (teardown-redis-for-test)))

;;; D. delete-oauth-state関数のテスト

(test delete-oauth-state-basic
  "正常系: stateの削除"
  (setup-redis-for-test)
  (unwind-protect
       (progn
         (lisp-blog.handler.oauth::set-oauth-state "delete-me")
         (is (lisp-blog.handler.oauth::verify-oauth-state "delete-me"))
         (lisp-blog.handler.oauth::delete-oauth-state "delete-me")
         (is (not (lisp-blog.handler.oauth::verify-oauth-state "delete-me"))))
    (teardown-redis-for-test)))

(test delete-oauth-state-nonexistent
  "正常系: 存在しないstateの削除"
  (setup-redis-for-test)
  (unwind-protect
       (progn
         ;; エラーなく実行される
         (finishes (lisp-blog.handler.oauth::delete-oauth-state "non-existent-state")))
    (teardown-redis-for-test)))

(test delete-oauth-state-nil
  "エッジケース: nilの削除"
  (setup-redis-for-test)
  (unwind-protect
       (progn
         ;; エラーなく実行される（何もしない）
         (finishes (lisp-blog.handler.oauth::delete-oauth-state nil)))
    (teardown-redis-for-test)))

(test delete-oauth-state-empty-string
  "エッジケース: 空文字列の削除"
  (setup-redis-for-test)
  (unwind-protect
       (finishes (lisp-blog.handler.oauth::delete-oauth-state ""))
    (teardown-redis-for-test)))

;;; E. google-auth-start関数のテスト（統合テスト）
;;; 注: google-auth-startとgoogle-auth-callbackはCaveman2の*request*と*response*に
;;; 強く依存しているため、ユニットテストが困難です。これらの関数は
;;; エンドツーエンドテストでカバーすることを推奨します。
;;; ここではヘルパー関数（set-oauth-state、verify-oauth-state、delete-oauth-state）の
;;; テストに集中しています。
