(in-package :lisp-blog-test)

;;; プロフィールサービスのテストスイート

(deftest profile-service-tests
  (testing "get-user-profile-with-valid-user"
    (with-empty-db
      (let* ((user (create-test-user))
             (profile (lisp-blog.service.profile:get-user-profile (mito:object-id user))))
        (ok (not (null profile))
            "プロフィールを取得できる")
        (ok (equal (mito:object-id user) (mito:object-id profile))
            "正しいユーザーが返される"))))

  (testing "get-user-profile-with-invalid-user"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.profile:get-user-profile 999999)
                nil)
            (lisp-blog.util.conditions:resource-not-found-error () t))
          "存在しないユーザーIDでresource-not-found-error")))

  (testing "update-user-profile-display-name"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user))
             (updated (lisp-blog.service.profile:update-user-profile
                       user-id
                       :display-name "New Display Name")))
        (ok (string= "New Display Name" (lisp-blog.model.user:user-display-name updated))
            "表示名が更新される"))))

  (testing "update-user-profile-bio-with-sanitization"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user))
             (updated (lisp-blog.service.profile:update-user-profile
                       user-id
                       :bio "<script>alert('XSS')</script>")))
        (ok (string= "&lt;script&gt;alert(&#039;XSS&#039;)&lt;/script&gt;"
                     (lisp-blog.model.user:user-bio updated))
            "bioのHTMLタグがエスケープされる"))))

  (testing "update-user-profile-bio-preserves-newlines"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user))
             (bio-with-newlines (concatenate 'string "Line1" (string #\Return) (string #\Newline) "Line2"))
             (updated (lisp-blog.service.profile:update-user-profile
                       user-id
                       :bio bio-with-newlines)))
        (ok (search (string #\Newline) (lisp-blog.model.user:user-bio updated))
            "改行が保持される"))))

  (testing "update-user-profile-valid-https-urls"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user))
             (updated (lisp-blog.service.profile:update-user-profile
                       user-id
                       :twitter-url "https://twitter.com/test"
                       :github-url "https://github.com/test"
                       :website-url "https://example.com")))
        (ok (string= "https://twitter.com/test" (lisp-blog.model.user:user-twitter-url updated))
            "Twitter URLが保存される")
        (ok (string= "https://github.com/test" (lisp-blog.model.user:user-github-url updated))
            "GitHub URLが保存される")
        (ok (string= "https://example.com" (lisp-blog.model.user:user-website-url updated))
            "Website URLが保存される"))))

  (testing "update-user-profile-rejects-http-urls"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.profile:update-user-profile
                   user-id
                   :twitter-url "http://insecure.com")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))
            "HTTP URLが拒否される"))))

  (testing "update-user-profile-rejects-javascript-urls"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.profile:update-user-profile
                   user-id
                   :github-url "javascript:alert(1)")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))
            "javascript: URLが拒否される"))))

  (testing "update-user-profile-rejects-empty-display-name"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.profile:update-user-profile
                   user-id
                   :display-name "   ")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))
            "空白のみの表示名が拒否される"))))

  (testing "update-user-profile-rejects-long-display-name"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.profile:update-user-profile
                   user-id
                   :display-name (make-string 101 :initial-element #\a))
                  nil)
              (lisp-blog.util.conditions:validation-error () t))
            "101文字の表示名が拒否される"))))

  (testing "update-user-profile-rejects-long-bio"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.profile:update-user-profile
                   user-id
                   :bio (make-string 501 :initial-element #\a))
                  nil)
              (lisp-blog.util.conditions:validation-error () t))
            "501文字のbioが拒否される"))))

  (testing "update-user-profile-accepts-nil-values"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user))
             ;; 最初に値を設定
             (_ (lisp-blog.service.profile:update-user-profile
                 user-id
                 :display-name "Test Name"
                 :bio "Test Bio"))
             ;; nilを渡しても既存の値は変わらない
             (updated (lisp-blog.service.profile:update-user-profile
                       user-id)))
        (declare (ignore _))
        (ok (string= "Test Name" (lisp-blog.model.user:user-display-name updated))
            "nilを渡しても既存値は保持される"))))

  (testing "update-user-profile-trims-display-name"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (mito:object-id user))
             (updated (lisp-blog.service.profile:update-user-profile
                       user-id
                       :display-name "  Trimmed Name  ")))
        (ok (string= "Trimmed Name" (lisp-blog.model.user:user-display-name updated))
            "表示名の前後空白がトリムされる"))))

  (testing "update-user-profile-with-invalid-user"
    (with-empty-db
      (ok (handler-case
              (progn
                (lisp-blog.service.profile:update-user-profile
                 999999
                 :display-name "Test")
                nil)
            (lisp-blog.util.conditions:resource-not-found-error () t))
          "存在しないユーザーIDでresource-not-found-error"))))
