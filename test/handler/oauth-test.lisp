(in-package :lisp-blog-test)

;;; OAuth認証ハンドラーのテストスイート

;;; ヘルパー関数

(defun setup-test-env ()
  "テスト用環境変数を設定"
  (lisp-blog.util.env:set-env "GOOGLE_CLIENT_ID" "test-client-id-123")
  (lisp-blog.util.env:set-env "GOOGLE_CLIENT_SECRET" "test-client-secret-456")
  (lisp-blog.util.env:set-env "GOOGLE_REDIRECT_URI" "http://localhost:8080/api/auth/google/callback"))

(defun clear-test-env ()
  "テスト用環境変数をクリア"
  (lisp-blog.util.env:clear-env "GOOGLE_CLIENT_ID")
  (lisp-blog.util.env:clear-env "GOOGLE_CLIENT_SECRET")
  (lisp-blog.util.env:clear-env "GOOGLE_REDIRECT_URI"))

;;; OAuth state管理のテスト

(deftest oauth-handler-tests
  (testing "set-oauth-state-basic: 正常系 - stateをRedisに保存"
    (setup-redis-for-test)
    (unwind-protect
         (progn
           (lisp-blog.handler.oauth::set-oauth-state "test-state-123")
           (let ((key (lisp-blog.handler.oauth::oauth-state-key "test-state-123")))
             (ok (not (null (redis:red-get key))))
             (ok (string= "1" (redis:red-get key)))
             ;; TTLが約600秒（10分）であることを確認
             (let ((ttl (redis:red-ttl key)))
               (ok (>= ttl 590))
               (ok (<= ttl 600)))))
      (teardown-redis-for-test)))

  (testing "set-oauth-state-overwrite: 正常系 - 同じstateを再保存（TTLリセット）"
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
               (ok (>= ttl 590))
               (ok (<= ttl 600)))))
      (teardown-redis-for-test)))

  (testing "set-oauth-state-multiple: 正常系 - 複数のstateを保存"
    (setup-redis-for-test)
    (unwind-protect
         (progn
           (lisp-blog.handler.oauth::set-oauth-state "state-1")
           (lisp-blog.handler.oauth::set-oauth-state "state-2")
           (lisp-blog.handler.oauth::set-oauth-state "state-3")
           (ok (not (null (redis:red-get (lisp-blog.handler.oauth::oauth-state-key "state-1")))))
           (ok (not (null (redis:red-get (lisp-blog.handler.oauth::oauth-state-key "state-2")))))
           (ok (not (null (redis:red-get (lisp-blog.handler.oauth::oauth-state-key "state-3"))))))
      (teardown-redis-for-test)))

  ;;; C. verify-oauth-state関数のテスト

  (testing "verify-oauth-state-valid: 正常系 - 有効なstateの検証"
    (setup-redis-for-test)
    (unwind-protect
         (progn
           (lisp-blog.handler.oauth::set-oauth-state "valid-state")
           (ok (lisp-blog.handler.oauth::verify-oauth-state "valid-state")))
      (teardown-redis-for-test)))

  (testing "verify-oauth-state-invalid: 正常系 - 無効なstateの検証"
    (setup-redis-for-test)
    (unwind-protect
         (ok (not (lisp-blog.handler.oauth::verify-oauth-state "invalid-state")))
      (teardown-redis-for-test)))

  (testing "verify-oauth-state-after-delete: 正常系 - 削除後のstate検証"
    (setup-redis-for-test)
    (unwind-protect
         (progn
           (lisp-blog.handler.oauth::set-oauth-state "delete-me")
           (ok (lisp-blog.handler.oauth::verify-oauth-state "delete-me"))
           (lisp-blog.handler.oauth::delete-oauth-state "delete-me")
           (ok (not (lisp-blog.handler.oauth::verify-oauth-state "delete-me"))))
      (teardown-redis-for-test)))

  (testing "verify-oauth-state-nil: 異常系 - nilの検証"
    (setup-redis-for-test)
    (unwind-protect
         (ok (not (lisp-blog.handler.oauth::verify-oauth-state nil)))
      (teardown-redis-for-test)))

  (testing "verify-oauth-state-empty-string: エッジケース - 空文字列の検証"
    (setup-redis-for-test)
    (unwind-protect
         (ok (not (lisp-blog.handler.oauth::verify-oauth-state "")))
      (teardown-redis-for-test)))

  (testing "verify-oauth-state-expired: 正常系 - 期限切れstateの検証"
    (setup-redis-for-test)
    (unwind-protect
         (progn
           (lisp-blog.handler.oauth::set-oauth-state "expire-me")
           ;; TTLを強制的に0に設定（期限切れシミュレーション）
           (redis:red-expire (lisp-blog.handler.oauth::oauth-state-key "expire-me") 0)
           ;; 1秒待機して期限切れを確実にする
           (sleep 1)
           (ok (not (lisp-blog.handler.oauth::verify-oauth-state "expire-me"))))
      (teardown-redis-for-test)))

  ;;; D. delete-oauth-state関数のテスト

  (testing "delete-oauth-state-basic: 正常系 - stateの削除"
    (setup-redis-for-test)
    (unwind-protect
         (progn
           (lisp-blog.handler.oauth::set-oauth-state "delete-me")
           (ok (lisp-blog.handler.oauth::verify-oauth-state "delete-me"))
           (lisp-blog.handler.oauth::delete-oauth-state "delete-me")
           (ok (not (lisp-blog.handler.oauth::verify-oauth-state "delete-me"))))
      (teardown-redis-for-test)))

  (testing "delete-oauth-state-nonexistent: 正常系 - 存在しないstateの削除"
    (setup-redis-for-test)
    (unwind-protect
         (progn
           ;; エラーなく実行される
           (ok (handler-case
                   (progn
                     (lisp-blog.handler.oauth::delete-oauth-state "non-existent-state")
                     t)
                 (error () nil))))
      (teardown-redis-for-test)))

  (testing "delete-oauth-state-nil: エッジケース - nilの削除"
    (setup-redis-for-test)
    (unwind-protect
         (progn
           ;; エラーなく実行される（何もしない）
           (ok (handler-case
                   (progn
                     (lisp-blog.handler.oauth::delete-oauth-state nil)
                     t)
                 (error () nil))))
      (teardown-redis-for-test)))

  (testing "delete-oauth-state-empty-string: エッジケース - 空文字列の削除"
    (setup-redis-for-test)
    (unwind-protect
         (ok (handler-case
                 (progn
                   (lisp-blog.handler.oauth::delete-oauth-state "")
                   t)
               (error () nil)))
      (teardown-redis-for-test))))

;;; E. google-auth-start関数のテスト（統合テスト）
;;; 注: google-auth-startとgoogle-auth-callbackはCaveman2の*request*と*response*に
;;; 強く依存しているため、ユニットテストが困難です。これらの関数は
;;; エンドツーエンドテストでカバーすることを推奨します。
;;; ここではヘルパー関数（set-oauth-state、verify-oauth-state、delete-oauth-state）の
;;; テストに集中しています。
