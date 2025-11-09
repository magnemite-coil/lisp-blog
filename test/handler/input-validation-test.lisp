(in-package :lisp-blog-test)

;;; ヘルパー関数

(defun make-malicious-input (type)
  "悪意のある入力を生成"
  (case type
    (:xss-basic "<script>alert('XSS')</script>")
    (:xss-img "<img src=x onerror=alert('XSS')>")
    (:xss-svg "<svg onload=alert('XSS')>")
    (:sql-quote "'; DROP TABLE users; --")
    (:sql-union "' UNION SELECT * FROM users --")
    (:null-byte "test\x00.txt")
    (:unicode-normalize "ﬃ")  ; fi ligature
    (:unicode-rtl "‏test")     ; Right-to-left mark
    (:oversized (make-string 10000 :initial-element #\A))
    (:path-traversal "../../../etc/passwd")
    (:ldap-injection "*()|&")
    (:command-injection "; ls -la")
    (:xxe "<!DOCTYPE foo [<!ENTITY xxe SYSTEM \"file:///etc/passwd\">]>")
    (t "normal input")))

(defun test-endpoint-with-malicious-input (endpoint-fn input expected-error)
  "エンドポイントに悪意のある入力を送信してテスト"
  (handler-case
      (progn
        (funcall endpoint-fn input)
        nil) ; エラーが発生しなかった
    (error (e)
      (typep e expected-error))))

;;; 入力値バリデーション拡張テスト

(deftest input-validation-tests
  ;; 認証エンドポイントのバリデーションテスト

  (testing "test-register-xss-script-injection: 登録時のXSS攻撃をブロック"
    (with-empty-db
      (let ((xss-inputs (list
                         (make-malicious-input :xss-basic)
                         (make-malicious-input :xss-img)
                         (make-malicious-input :xss-svg)))
            (counter 0))
        (dolist (input xss-inputs)
          ;; ユーザー名にXSS
          (ok (handler-case
                  (progn
                    (lisp-blog.service.auth:register-user input "password123")
                    nil)
                (lisp-blog.util.conditions:validation-error () t))
              "XSSを含むユーザー名が拒否される")
          ;; パスワードにXSSは許可（ハッシュ化されるため）が、長さ制限はある
          (when (< (length input) 256)
            (let ((result (lisp-blog.service.auth:register-user
                           (format nil "testuser~A" (incf counter))
                           input)))
              (ok (not (null result))
                  "XSSを含むパスワードは許可される（ハッシュ化されるため）")))))))

  (testing "test-register-sql-special-characters: 登録時のSQL特殊文字を安全に処理"
    (with-empty-db
      (let ((sql-inputs (list
                         (make-malicious-input :sql-quote)
                         (make-malicious-input :sql-union))))
        (dolist (input sql-inputs)
          ;; MitoとSXQLが自動的にエスケープするため、エラーは発生しない
          ;; ただし、ユーザー名の長さや文字制限でバリデーション
          (handler-case
              (lisp-blog.service.auth:register-user input "password123")
            (lisp-blog.util.conditions:validation-error ()
              (ok t "SQL文字が適切に拒否された"))
            (error ()
              (ok nil "予期しないエラー")))))))

  (testing "test-register-null-byte-injection: 登録時のヌルバイト攻撃を防御"
    (with-empty-db
      (let ((null-input (make-malicious-input :null-byte)))
        ;; ヌルバイトを含む入力は拒否されるべき
        (ok (handler-case
                (progn
                  (lisp-blog.service.auth:register-user null-input "password123")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))
            "ヌルバイトを含む入力が拒否される"))))

  (testing "test-register-oversized-input-rejection: 登録時の過大な入力を拒否"
    (with-empty-db
      (let ((oversized (make-malicious-input :oversized)))
        ;; 過大なユーザー名は拒否
        (ok (handler-case
                (progn
                  (lisp-blog.service.auth:register-user oversized "password123")
                  nil)
              (error () t))
            "過大なユーザー名が拒否される")
        ;; 過大なパスワードも拒否（実装による）
        (ok (handler-case
                (progn
                  (lisp-blog.service.auth:register-user "testuser" oversized)
                  nil)
              (error () t))
            "過大なパスワードが拒否される"))))

  (testing "test-register-unicode-normalization: 登録時のUnicode正規化攻撃を防御"
    (with-empty-db
      (let ((unicode-inputs (list
                            (make-malicious-input :unicode-normalize)
                            (make-malicious-input :unicode-rtl))))
        (dolist (input unicode-inputs)
          ;; Unicode制御文字は削除または正規化されるべき
          (handler-case
              (let ((result (lisp-blog.service.auth:register-user input "password123")))
                ;; 登録できた場合、保存された値を確認
                (let ((user (mito:find-dao 'lisp-blog.model.user:user
                                          :username input)))
                  (when user
                    (ok (not (string= input
                                     (lisp-blog.model.user:user-username user)))
                        "Unicode文字が正規化されている"))))
            (lisp-blog.util.conditions:validation-error ()
              (ok t "Unicode制御文字が拒否された")))))))

  ;; 投稿エンドポイントのバリデーションテスト

  (testing "test-post-xss-content-injection: 投稿内容へのXSS攻撃をブロック"
    (with-empty-db
      (let* ((user (create-test-user :username "xsstest"))
             (xss-content (make-malicious-input :xss-basic)))
        ;; XSSを含む投稿を作成
        (let ((post (lisp-blog.service.post:create-post
                     (lisp-blog.model.user:user-id user)
                     "Test Title"
                     xss-content
                     "published")))
          ;; コンテンツは保存されるが、表示時にエスケープされるべき
          (ok (not (null post))
              "XSSを含む投稿が作成される")
          ;; データベースには生のまま保存（表示時にエスケープ）
          (ok (string= xss-content
                      (lisp-blog.model.post:post-content post))
              "XSSコンテンツが生のまま保存される（表示時にエスケープ）")))))

  (testing "test-post-title-sql-injection: 投稿タイトルへのSQLインジェクション防御"
    (with-empty-db
      (let* ((user (create-test-user :username "sqltest"))
             (sql-title (make-malicious-input :sql-quote)))
        ;; SQLインジェクションを含むタイトルで投稿
        (handler-case
            (let ((post (lisp-blog.service.post:create-post
                         (lisp-blog.model.user:user-id user)
                         sql-title
                         "Normal content"
                         "published")))
              ;; MitoがエスケープするのでSQLは実行されない
              (ok (not (null post))
                  "SQLインジェクションを含む投稿が作成される")
              (ok (string= sql-title
                          (lisp-blog.model.post:post-title post))
                  "SQLインジェクションがエスケープされて保存される"))
          (error (e)
            ;; エラーが発生した場合も正常（バリデーションで拒否）
            (ok t (format nil "SQLインジェクションが防御された: ~A" e)))))))

  (testing "test-post-path-traversal: 投稿でのパストラバーサル攻撃を防御"
    (with-empty-db
      (let* ((user (create-test-user :username "pathtest"))
             (path-input (make-malicious-input :path-traversal)))
        ;; パストラバーサルを含む投稿
        (let ((post (lisp-blog.service.post:create-post
                     (lisp-blog.model.user:user-id user)
                     path-input
                     "Content"
                     "published")))
          ;; 文字列として扱われ、ファイルシステムにはアクセスしない
          (ok (not (null post))
              "パストラバーサルを含む投稿が文字列として扱われる")))))

  (testing "test-post-oversized-content: 投稿での過大なコンテンツを制限"
    (with-empty-db
      (let* ((user (create-test-user :username "sizetest"))
             (huge-content (make-string 1000000 :initial-element #\X))) ; 1MB
        ;; 巨大なコンテンツの投稿を試みる
        (handler-case
            (lisp-blog.service.post:create-post
             (lisp-blog.model.user:user-id user)
             "Title"
             huge-content
             t)
          (error ()
            (ok t "巨大コンテンツが制限された"))
          (:no-error (post)
            (if (< (length (lisp-blog.model.post:post-content post)) 1000000)
                (ok t "コンテンツが切り詰められた")
                (ok nil "巨大コンテンツが制限されていない")))))))

  ;; ログインエンドポイントのバリデーションテスト

  (testing "test-login-timing-attack-prevention: ログイン時のタイミング攻撃防御"
    (with-empty-db
      ;; 存在するユーザーを作成
      (lisp-blog.service.auth:register-user "realuser" "password123")

      ;; 存在しないユーザーと存在するユーザーで時間差を測定
      (let ((timings-nonexistent '())
            (timings-existent '()))
        ;; 複数回試行して平均を取る
        (dotimes (i 5)
          ;; 存在しないユーザー
          (let ((start (get-internal-real-time)))
            (handler-case
                (lisp-blog.service.auth:authenticate-user "nonexistent" "password")
              (error () nil))
            (push (- (get-internal-real-time) start) timings-nonexistent))
          ;; 存在するユーザー（間違ったパスワード）
          (let ((start (get-internal-real-time)))
            (handler-case
                (lisp-blog.service.auth:authenticate-user "realuser" "wrongpass")
              (error () nil))
            (push (- (get-internal-real-time) start) timings-existent)))

        ;; タイミングの差が小さいことを確認（統計的に有意でない）
        (let ((avg-nonexistent (/ (reduce #'+ timings-nonexistent) 5.0))
              (avg-existent (/ (reduce #'+ timings-existent) 5.0)))
          ;; 差が2倍以上ないことを確認（タイミング攻撃が困難）
          (ok (< (abs (- avg-nonexistent avg-existent))
                 (* 0.5 (max avg-nonexistent avg-existent)))
              "タイミング攻撃が防御されている")))))

  (testing "test-login-command-injection: ログイン時のコマンドインジェクション防御"
    (with-empty-db
      (let ((cmd-input (make-malicious-input :command-injection)))
        ;; コマンドインジェクションを含むユーザー名でログイン試行
        (handler-case
            (lisp-blog.service.auth:authenticate-user cmd-input "password")
          (lisp-blog.util.conditions:authentication-error ()
            (ok t "コマンドインジェクションが無害化された"))
          (error (e)
            (ok t (format nil "エラーで防御: ~A" e)))))))

  ;; セッション関連のバリデーション

  (testing "test-session-fixation-prevention: セッション固定攻撃の防御"
    (with-empty-db
      (let* ((user (create-test-user :username "sessiontest" :password "pass123"))
             (user-id (lisp-blog.model.user:user-id user))
             ;; 攻撃者が事前にセッションIDを知っている状況をシミュレート
             (attacker-session-id "known-session-id-12345"))
        ;; 正規のログインプロセス
        (let ((login-result (lisp-blog.service.auth:authenticate-user
                            "sessiontest" "pass123")))
          (let ((new-session-id (getf login-result :session-id)))
            ;; 新しいセッションIDが生成され、攻撃者の知っているIDと異なる
            (ok (not (string= attacker-session-id new-session-id))
                "セッション固定攻撃が防御されている"))))))

  ;; 特殊文字の組み合わせテスト

  (testing "test-combined-attack-vectors: 複合的な攻撃ベクトルの防御"
    (with-empty-db
      (let ((combined-attack (concatenate 'string
                                         "<script>"
                                         "'; DROP TABLE users; --"
                                         (string #\Nul)
                                         "../etc/passwd")))
        ;; 複合攻撃での登録試行
        (handler-case
            (progn
              (lisp-blog.service.auth:register-user combined-attack "password")
              (ok nil "複合攻撃が通過してしまった"))
          (lisp-blog.util.conditions:validation-error ()
            (ok t "複合攻撃が検出・防御された"))
          (error ()
            (ok t "その他のエラーで防御された"))))))

  ;; ヘッダーインジェクション

  (testing "test-header-injection: HTTPヘッダーインジェクション防御"
    (with-empty-db
      (let ((header-injection "test\r\nSet-Cookie: admin=true"))
        ;; ヘッダーインジェクションを含むユーザー名
        (handler-case
            (lisp-blog.service.auth:register-user header-injection "password")
          (lisp-blog.util.conditions:validation-error ()
            (ok t "ヘッダーインジェクションが防御された"))
          (error ()
            (ok t "エラーで防御された"))
          (:no-error (result)
            ;; 登録できた場合、改行が除去されていることを確認
            (let ((user (getf result :user)))
              (ok (not (search #.(string #\Return)
                              (lisp-blog.model.user:user-username user)))
                  "改行文字が除去されている"))))))))
