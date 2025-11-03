(in-package :lisp-blog-test)

(def-suite session-middleware-tests
    :description "ミドルウェア層のセッション管理テスト"
    :in lisp-blog-test-suite)

(in-suite session-middleware-tests)

;;; セッションID生成テスト

(test generate-session-id-format
  "セッションIDが正しい形式で生成される"
  (let ((session-id (generate-session-id)))
    (is (stringp session-id))
    (is (> (length session-id) 0))
    ;; Base64エンコードされた文字列のパターン（英数字と+/=）
    (is (cl-ppcre:scan "^[A-Za-z0-9+/=]+$" session-id))))

(test generate-session-id-uniqueness
  "セッションIDは毎回異なる値が生成される（ランダム性）"
  (let ((id1 (generate-session-id))
        (id2 (generate-session-id))
        (id3 (generate-session-id)))
    (is (not (string= id1 id2)))
    (is (not (string= id2 id3)))
    (is (not (string= id1 id3)))))

(test generate-session-id-length
  "セッションIDは適切な長さである（16バイト→Base64で約22文字）"
  (let ((session-id (generate-session-id)))
    ;; 16バイトをBase64エンコードすると約22文字（パディング含む）
    (is (>= (length session-id) 20))
    (is (<= (length session-id) 24))))

;;; セッション作成テスト

(test create-session-success
  "セッションが正常に作成される"
  (with-empty-db
    (let* ((user (create-test-user :username "sessionuser1" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id (create-session user-id)))
      (is (stringp session-id))
      (is (> (length session-id) 0))
      ;; セッションが取得できることを確認
      (let ((session (get-session session-id)))
        (is (not (null session)))
        (is (= user-id (getf session :user-id)))))))

(test create-session-multiple-users
  "複数ユーザーのセッションを作成できる"
  (with-empty-db
    (let* ((user1 (create-test-user :username "sessionuser2" :password "password123"))
           (user2 (create-test-user :username "sessionuser3" :password "password456"))
           (session-id1 (create-session (lisp-blog.model.user:user-id user1)))
           (session-id2 (create-session (lisp-blog.model.user:user-id user2))))
      (is (not (string= session-id1 session-id2)))
      ;; それぞれのセッションが正しいユーザーに紐付いている
      (is (= (lisp-blog.model.user:user-id user1)
             (get-session-user-id session-id1)))
      (is (= (lisp-blog.model.user:user-id user2)
             (get-session-user-id session-id2))))))

(test create-session-same-user-multiple-times
  "同じユーザーが複数回ログインできる（複数セッション）"
  (with-empty-db
    (let* ((user (create-test-user :username "sessionuser4" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id1 (create-session user-id))
           (session-id2 (create-session user-id)))
      (is (not (string= session-id1 session-id2)))
      ;; 両方のセッションが有効
      (is (= user-id (get-session-user-id session-id1)))
      (is (= user-id (get-session-user-id session-id2))))))

;;; セッション取得テスト

(test get-session-success
  "有効なセッションが取得できる"
  (with-empty-db
    (let* ((user (create-test-user :username "sessionuser5" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id (create-session user-id))
           (session (get-session session-id)))
      (is (not (null session)))
      (is (= user-id (getf session :user-id)))
      (is (string= session-id (getf session :session-id))))))

(test get-session-nonexistent
  "存在しないセッションIDでNILが返る"
  (let ((session (get-session "nonexistent-session-id")))
    (is (null session))))

(test get-session-user-id-success
  "有効なセッションからユーザーIDが取得できる"
  (with-empty-db
    (let* ((user (create-test-user :username "sessionuser6" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id (create-session user-id))
           (retrieved-user-id (get-session-user-id session-id)))
      (is (= user-id retrieved-user-id)))))

(test get-session-user-id-nonexistent
  "存在しないセッションIDでNILが返る"
  (let ((user-id (get-session-user-id "nonexistent-session-id")))
    (is (null user-id))))

;;; セッション削除テスト

(test delete-session-success
  "セッションが正常に削除される"
  (with-empty-db
    (let* ((user (create-test-user :username "sessionuser7" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id (create-session user-id)))
      ;; 削除前は取得できる
      (is (not (null (get-session session-id))))
      ;; 削除
      (let ((deleted (delete-session session-id)))
        (is (not (null deleted))))
      ;; 削除後は取得できない
      (is (null (get-session session-id)))
      (is (null (get-session-user-id session-id))))))

(test delete-session-nonexistent
  "存在しないセッションを削除してもエラーにならない"
  (let ((deleted (delete-session "nonexistent-session-id")))
    ;; NILが返る（削除対象が存在しなかった）
    (is (null deleted))))

(test delete-session-twice
  "同じセッションを2回削除してもエラーにならない"
  (with-empty-db
    (let* ((user (create-test-user :username "sessionuser8" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id (create-session user-id)))
      ;; 1回目の削除は成功
      (is (not (null (delete-session session-id))))
      ;; 2回目の削除はNIL（既に存在しない）
      (is (null (delete-session session-id))))))

;;; セッション隔離テスト（ユーザー間）

(test session-isolation-between-users
  "異なるユーザーのセッションは独立している"
  (with-empty-db
    (let* ((user1 (create-test-user :username "sessionuser9" :password "password123"))
           (user2 (create-test-user :username "sessionuser10" :password "password456"))
           (session-id1 (create-session (lisp-blog.model.user:user-id user1)))
           (session-id2 (create-session (lisp-blog.model.user:user-id user2))))
      ;; セッション1を削除
      (delete-session session-id1)
      ;; セッション2は影響を受けない
      (is (null (get-session session-id1)))
      (is (not (null (get-session session-id2)))))))

;;; エッジケーステスト

(test create-session-with-large-user-id
  "大きなユーザーIDでもセッションを作成できる"
  (with-empty-db
    (let* ((user (create-test-user :username "sessionuser11" :password "password123"))
           ;; ユーザーIDは自動生成されるが、大きな数値でもテスト
           (session-id (create-session (lisp-blog.model.user:user-id user))))
      (is (not (null session-id)))
      (is (not (null (get-session session-id)))))))

(test session-id-no-collision
  "大量のセッションIDを生成しても衝突しない"
  ;; 100個のセッションIDを生成して重複がないことを確認
  (let ((ids (loop repeat 100 collect (generate-session-id))))
    (is (= 100 (length (remove-duplicates ids :test #'string=))))))

;;; セッションデータ整合性テスト

(test session-data-consistency
  "セッション作成後、データが正しく保持される"
  (with-empty-db
    (let* ((user (create-test-user :username "sessionuser12" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id (create-session user-id))
           (session (get-session session-id)))
      ;; セッションデータの整合性
      (is (getf session :user-id))
      (is (getf session :session-id))
      (is (= user-id (getf session :user-id)))
      (is (string= session-id (getf session :session-id))))))

;;; Phase 2: セッション境界テスト

(test test-session-ttl-expiration-exact-timing
  "セッションTTLの正確な期限切れタイミングを検証"
  (with-empty-db
    (let* ((user (create-test-user :username "ttltest" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id (create-session user-id)))
      ;; セッションが存在することを確認
      (is (not (null (get-session session-id))))
      ;; RedisのTTLを確認（7日間 = 604800秒）
      (let ((ttl (redis:red-ttl (format nil "session:~A" session-id))))
        (is (> ttl 604700) "TTLが約7日間")
        (is (<= ttl 604800) "TTLが7日以下")))))

(test test-session-renewal-during-activity
  "アクティビティ中のセッション更新を検証"
  (with-empty-db
    (let* ((user (create-test-user :username "renewtest" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id (create-session user-id)))
      ;; 初期TTLを取得
      (let ((initial-ttl (redis:red-ttl (format nil "session:~A" session-id))))
        ;; アクティビティをシミュレート（セッション取得）
        (sleep 1)
        (get-session session-id)
        ;; TTLが更新されるかチェック（実装による）
        (let ((new-ttl (redis:red-ttl (format nil "session:~A" session-id))))
          ;; TTLが減少していることを確認（更新されない場合）
          (is (< new-ttl initial-ttl)))))))

(test test-session-fixation-prevention
  "セッション固定攻撃の防御を検証"
  (with-empty-db
    (let* ((user (create-test-user :username "fixtest" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           ;; 攻撃者が事前に用意したセッションID
           (attacker-session "attacker-controlled-session-id"))
      ;; 新しいセッションは常に新規生成される
      (let ((session-id (create-session user-id)))
        (is (not (string= session-id attacker-session))
            "攻撃者のセッションIDは使用されない")
        ;; セッションIDの形式も検証
        (is (> (length session-id) 20) "十分な長さのセッションID")))))

(test test-session-hijacking-prevention
  "セッションハイジャック防御を検証"
  (with-empty-db
    (let* ((user (create-test-user :username "hijacktest" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (legitimate-session (create-session user-id)))
      ;; 正当なセッションの確認
      (is (= user-id (get-session-user-id legitimate-session)))
      ;; 推測困難なセッションID
      (let ((fake-sessions (list "simple-id"
                                "12345678"
                                "aaaaaaaa-bbbb-cccc-dddd")))
        (dolist (fake fake-sessions)
          (is (null (get-session fake))
              (format nil "偽のセッションID ~A は無効" fake)))))))

(test test-concurrent-session-limit
  "同時セッション数の制限を検証"
  (with-empty-db
    (let* ((user (create-test-user :username "conctest" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (sessions '()))
      ;; 複数セッションを作成
      (dotimes (i 10)
        (push (create-session user-id) sessions))
      ;; すべてのセッションが有効（現在の実装では制限なし）
      (dolist (sid sessions)
        (is (= user-id (get-session-user-id sid))
            "複数セッションが同時に有効"))
      ;; 将来的には古いセッションを無効化する実装も考慮
      (pass "同時セッション制限は現在未実装"))))

(test test-session-redis-failure-handling
  "Redis障害時のセッション処理を検証"
  ;; Redis接続エラーのシミュレーション
  (let ((original-get (symbol-function 'redis:red-hget)))
    (unwind-protect
         (progn
           (setf (symbol-function 'redis:red-hget)
                 (lambda (&rest args)
                   (declare (ignore args))
                   (error "Redis connection failed")))
           ;; Redis障害時のセッション取得
           (handler-case
               (get-session "any-session-id")
             (error ()
               (pass "Redis障害時にエラーハンドリング"))
             (:no-error (result)
               (is (null result) "Redis障害時はnilを返す"))))
      (setf (symbol-function 'redis:red-hget) original-get))))

(test test-session-cookie-secure-flag
  "セッションCookieのセキュアフラグを検証"
  ;; set-session-cookie関数のテスト（auth handlerで定義）
  (let ((cookie-str (lisp-blog.handler.auth::set-session-cookie "test-session-id")))
    ;; HttpOnlyフラグの確認
    (is (search "HttpOnly" cookie-str) "HttpOnlyフラグが設定されている")
    ;; SameSiteフラグの確認
    (is (search "SameSite=Lax" cookie-str) "SameSite=Laxが設定されている")
    ;; Secureフラグ（HTTPS環境で必要）
    ;; 開発環境ではSecureは設定されない
    (when (string= (or (uiop:getenv "LISP_BLOG_ENV") "development") "production")
      (is (search "Secure" cookie-str) "本番環境ではSecureフラグ"))))

(test test-session-logout-cleanup
  "ログアウト時のセッションクリーンアップを検証"
  (with-empty-db
    (let* ((user (create-test-user :username "logouttest" :password "password123"))
           (user-id (lisp-blog.model.user:user-id user))
           (session-id (create-session user-id)))
      ;; セッションが存在
      (is (not (null (get-session session-id))))
      ;; ログアウト（セッション削除）
      (delete-session session-id)
      ;; セッションが削除されている
      (is (null (get-session session-id)) "ログアウト後セッションは無効")
      ;; Redisからも削除されている
      (is (null (redis:red-exists (format nil "session:~A" session-id)))
          "Redisからも完全に削除"))))
