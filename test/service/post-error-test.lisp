(in-package :lisp-blog-test)

;;; Post Service層のエラーハンドリングテストスイート（Rove版）

(deftest post-service-error-tests
  ;;; create-post のエラーハンドリングテスト

  (testing "create-post-invalid-title-empty: 空のタイトルでバリデーションエラーが発生すること"
    (ok (signals lisp-blog.util.conditions:validation-error
          (lisp-blog.service.post:create-post 1 "" "Content")))

    (handler-case
        (lisp-blog.service.post:create-post 1 "" "Content")
      (lisp-blog.util.conditions:validation-error (e)
        (ok (string= "title" (lisp-blog.util.conditions:error-field e)))
        (ok (search "Invalid title" (lisp-blog.util.conditions:error-message e))))))

  (testing "create-post-invalid-title-too-long: 長すぎるタイトルでバリデーションエラーが発生すること"
    (let ((long-title (make-string 256 :initial-element #\a)))
      (ok (signals lisp-blog.util.conditions:validation-error
            (lisp-blog.service.post:create-post 1 long-title "Content")))

      (handler-case
          (lisp-blog.service.post:create-post 1 long-title "Content")
        (lisp-blog.util.conditions:validation-error (e)
          (ok (string= "title" (lisp-blog.util.conditions:error-field e)))))))

  (testing "create-post-invalid-title-non-string: 文字列でないタイトルでバリデーションエラーが発生すること"
    (ok (signals lisp-blog.util.conditions:validation-error
          (lisp-blog.service.post:create-post 1 123 "Content")))

    (ok (signals lisp-blog.util.conditions:validation-error
          (lisp-blog.service.post:create-post 1 nil "Content"))))

  (testing "create-post-invalid-content-empty: 空の本文でバリデーションエラーが発生すること"
    (ok (signals lisp-blog.util.conditions:validation-error
          (lisp-blog.service.post:create-post 1 "Title" "")))

    (handler-case
        (lisp-blog.service.post:create-post 1 "Title" "")
      (lisp-blog.util.conditions:validation-error (e)
        (ok (string= "content" (lisp-blog.util.conditions:error-field e)))
        (ok (search "Invalid content" (lisp-blog.util.conditions:error-message e))))))

  (testing "create-post-invalid-content-too-long: 長すぎる本文でバリデーションエラーが発生すること"
    (let ((long-content (make-string 100001 :initial-element #\a)))
      (ok (signals lisp-blog.util.conditions:validation-error
            (lisp-blog.service.post:create-post 1 "Title" long-content)))

      (handler-case
          (lisp-blog.service.post:create-post 1 "Title" long-content)
        (lisp-blog.util.conditions:validation-error (e)
          (ok (string= "content" (lisp-blog.util.conditions:error-field e)))))))

  (testing "create-post-invalid-content-non-string: 文字列でない本文でバリデーションエラーが発生すること"
    (ok (signals lisp-blog.util.conditions:validation-error
          (lisp-blog.service.post:create-post 1 "Title" 123)))

    (ok (signals lisp-blog.util.conditions:validation-error
          (lisp-blog.service.post:create-post 1 "Title" nil))))

  (testing "create-post-invalid-status: 不正なステータスでバリデーションエラーが発生すること"
    (ok (signals lisp-blog.util.conditions:validation-error
          (lisp-blog.service.post:create-post 1 "Title" "Content" "invalid-status")))

    (handler-case
        (lisp-blog.service.post:create-post 1 "Title" "Content" "invalid-status")
      (lisp-blog.util.conditions:validation-error (e)
        (ok (string= "status" (lisp-blog.util.conditions:error-field e)))
        (ok (search "Invalid status" (lisp-blog.util.conditions:error-message e))))))

  (testing "create-post-valid-statuses: 有効なステータス（draft, published）で成功すること"
    (with-empty-db
      (let ((user (create-test-user :username "postuser1" :password "password123")))
        ;; draft
        (let ((post1 (lisp-blog.service.post:create-post
                      (lisp-blog.model.user:user-id user)
                      "Test Post 1"
                      "Test content"
                      "draft")))
          (ok (not (null post1)))
          (ok (string= "draft" (lisp-blog.model.post:post-status post1))))

        ;; published
        (let ((post2 (lisp-blog.service.post:create-post
                      (lisp-blog.model.user:user-id user)
                      "Test Post 2"
                      "Test content"
                      "published")))
          (ok (not (null post2)))
          (ok (string= "published" (lisp-blog.model.post:post-status post2)))))))

  (testing "create-post-multiple-validation-errors: 複数のバリデーションエラー（最初のエラーで停止）"
    ;; タイトルとコンテンツの両方が不正な場合、最初にチェックされるタイトルでエラー
    (handler-case
        (lisp-blog.service.post:create-post 1 "" "")
      (lisp-blog.util.conditions:validation-error (e)
        (ok (string= "title" (lisp-blog.util.conditions:error-field e))))))

  ;;; update-post のエラーハンドリングテスト

  (testing "update-post-invalid-title: 更新時の不正なタイトルでバリデーションエラーが発生すること"
    (with-empty-db
      (let* ((user (create-test-user :username "updateuser1" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Original Title"
                                    :content "Original Content")))

        ;; 空のタイトル
        (ok (signals lisp-blog.util.conditions:validation-error
              (lisp-blog.service.post:update-post post "" "New content")))

        ;; 長すぎるタイトル
        (let ((long-title (make-string 256 :initial-element #\a)))
          (ok (signals lisp-blog.util.conditions:validation-error
                (lisp-blog.service.post:update-post post long-title "New content")))))))

  (testing "update-post-invalid-content: 更新時の不正な本文でバリデーションエラーが発生すること"
    (with-empty-db
      (let* ((user (create-test-user :username "updateuser2" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Original Title"
                                    :content "Original Content")))

        ;; 空の本文
        (ok (signals lisp-blog.util.conditions:validation-error
              (lisp-blog.service.post:update-post post "New title" "")))

        ;; 長すぎる本文
        (let ((long-content (make-string 100001 :initial-element #\a)))
          (ok (signals lisp-blog.util.conditions:validation-error
                (lisp-blog.service.post:update-post post "New title" long-content)))))))

  (testing "update-post-error-does-not-modify-data: バリデーションエラー時にデータが変更されないこと"
    (with-empty-db
      (let* ((user (create-test-user :username "updateuser3" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Original Title"
                                    :content "Original Content"))
             (original-title (lisp-blog.model.post:post-title post))
             (original-content (lisp-blog.model.post:post-content post)))

        ;; バリデーションエラーを発生させる
        (handler-case
            (lisp-blog.service.post:update-post post "" "New content")
          (lisp-blog.util.conditions:validation-error (e)
            ;; エラーが発生してもデータは変更されていない
            (ok (string= original-title (lisp-blog.model.post:post-title post)))
            (ok (string= original-content (lisp-blog.model.post:post-content post))))))))

  ;;; publish-draft のエラーハンドリングテスト

  (testing "publish-draft-already-published: 既に公開済みの投稿を公開しようとするとビジネスロジックエラーが発生すること"
    (with-empty-db
      (let* ((user (create-test-user :username "publishuser1" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Test Post"
                                    :content "Test Content"
                                    :status "published")))

        ;; 公開済み投稿を再度公開しようとする
        (ok (signals lisp-blog.util.conditions:business-logic-error
              (lisp-blog.service.post:publish-draft post)))

        ;; エラーの詳細を確認
        (handler-case
            (lisp-blog.service.post:publish-draft post)
          (lisp-blog.util.conditions:business-logic-error (e)
            (ok (eq :post-already-published (lisp-blog.util.conditions:error-code e)))
            (ok (search "already published" (lisp-blog.util.conditions:error-message e))))))))

  (testing "publish-draft-success: 下書きの公開が成功すること"
    (with-empty-db
      (let* ((user (create-test-user :username "publishuser2" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Draft Post"
                                    :content "Draft Content"
                                    :status "draft")))

        ;; 公開前はdraft
        (ok (string= "draft" (lisp-blog.model.post:post-status post)))

        ;; 公開処理
        (let ((published-post (lisp-blog.service.post:publish-draft post)))
          (ok (not (null published-post)))
          (ok (string= "published" (lisp-blog.model.post:post-status published-post)))))))

  (testing "publish-draft-does-not-modify-on-error: エラー時にステータスが変更されないこと"
    (with-empty-db
      (let* ((user (create-test-user :username "publishuser3" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Published Post"
                                    :content "Content"
                                    :status "published")))

        ;; エラーを発生させる
        (handler-case
            (lisp-blog.service.post:publish-draft post)
          (lisp-blog.util.conditions:business-logic-error (e)
            ;; ステータスは変更されていない
            (ok (string= "published" (lisp-blog.model.post:post-status post))))))))

  ;;; unpublish-post のエラーハンドリングテスト

  (testing "unpublish-post-already-draft: 既に下書き状態の投稿を下書きに戻そうとするとビジネスロジックエラーが発生すること"
    (with-empty-db
      (let* ((user (create-test-user :username "unpublishuser1" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Draft Post"
                                    :content "Draft Content"
                                    :status "draft")))

        ;; 下書き投稿を再度下書きに戻そうとする
        (ok (signals lisp-blog.util.conditions:business-logic-error
              (lisp-blog.service.post:unpublish-post post)))

        ;; エラーの詳細を確認
        (handler-case
            (lisp-blog.service.post:unpublish-post post)
          (lisp-blog.util.conditions:business-logic-error (e)
            (ok (eq :post-already-draft (lisp-blog.util.conditions:error-code e)))
            (ok (search "already a draft" (lisp-blog.util.conditions:error-message e))))))))

  (testing "unpublish-post-success: 公開記事の下書き化が成功すること"
    (with-empty-db
      (let* ((user (create-test-user :username "unpublishuser2" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Published Post"
                                    :content "Published Content"
                                    :status "published")))

        ;; 下書き化前はpublished
        (ok (string= "published" (lisp-blog.model.post:post-status post)))

        ;; 下書き化処理
        (let ((draft-post (lisp-blog.service.post:unpublish-post post)))
          (ok (not (null draft-post)))
          (ok (string= "draft" (lisp-blog.model.post:post-status draft-post)))))))

  (testing "unpublish-post-does-not-modify-on-error: エラー時にステータスが変更されないこと"
    (with-empty-db
      (let* ((user (create-test-user :username "unpublishuser3" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Draft Post"
                                    :content "Content"
                                    :status "draft")))

        ;; エラーを発生させる
        (handler-case
            (lisp-blog.service.post:unpublish-post post)
          (lisp-blog.util.conditions:business-logic-error (e)
            ;; ステータスは変更されていない
            (ok (string= "draft" (lisp-blog.model.post:post-status post))))))))

  ;;; バリデーション関数のテスト

  (testing "validate-title-edge-cases: タイトルバリデーションの境界値テスト"
    ;; 有効なタイトル
    (ok (lisp-blog.service.post:validate-title "a"))  ; 最小長（1文字）
    (ok (lisp-blog.service.post:validate-title (make-string 255 :initial-element #\a)))  ; 最大長（255文字）
    (ok (lisp-blog.service.post:validate-title "Normal Title"))

    ;; 無効なタイトル
    (ok (not (lisp-blog.service.post:validate-title "")))  ; 空文字
    (ok (not (lisp-blog.service.post:validate-title (make-string 256 :initial-element #\a))))  ; 長すぎる
    (ok (not (lisp-blog.service.post:validate-title nil)))  ; nil
    (ok (not (lisp-blog.service.post:validate-title 123)))  ; 数値
    (ok (not (lisp-blog.service.post:validate-title '("list")))))  ; リスト

  (testing "validate-content-edge-cases: 本文バリデーションの境界値テスト"
    ;; 有効な本文
    (ok (lisp-blog.service.post:validate-content "a"))  ; 最小長（1文字）
    (ok (lisp-blog.service.post:validate-content (make-string 100000 :initial-element #\a)))  ; 最大長（100,000文字）
    (ok (lisp-blog.service.post:validate-content "Normal content"))

    ;; 無効な本文
    (ok (not (lisp-blog.service.post:validate-content "")))  ; 空文字
    (ok (not (lisp-blog.service.post:validate-content (make-string 100001 :initial-element #\a))))  ; 長すぎる
    (ok (not (lisp-blog.service.post:validate-content nil)))  ; nil
    (ok (not (lisp-blog.service.post:validate-content 123)))  ; 数値
    (ok (not (lisp-blog.service.post:validate-content '("list")))))  ; リスト

  (testing "validate-status-edge-cases: ステータスバリデーションのテスト"
    ;; 有効なステータス
    (ok (lisp-blog.service.post:validate-status "draft"))
    (ok (lisp-blog.service.post:validate-status "published"))

    ;; 無効なステータス
    (ok (not (lisp-blog.service.post:validate-status "Draft")))  ; 大文字
    (ok (not (lisp-blog.service.post:validate-status "PUBLISHED")))  ; 大文字
    (ok (not (lisp-blog.service.post:validate-status "invalid")))
    (ok (not (lisp-blog.service.post:validate-status "")))
    (ok (not (lisp-blog.service.post:validate-status nil)))
    (ok (not (lisp-blog.service.post:validate-status 123))))

  ;;; エラーハンドリングの階層的なテスト

  (testing "catch-validation-error-as-parent-condition: validation-errorをlisp-blog-errorとしてキャッチできること"
    (let ((caught nil))
      (handler-case
          (lisp-blog.service.post:create-post 1 "" "Content")
        ;; 親条件でキャッチ
        (lisp-blog.util.conditions:lisp-blog-error (e)
          (setf caught t)
          (ok (typep e 'lisp-blog.util.conditions:validation-error))))
      (ok (eq t caught))))

  (testing "catch-business-logic-error-as-parent-condition: business-logic-errorをlisp-blog-errorとしてキャッチできること"
    (with-empty-db
      (let* ((user (create-test-user :username "catchuser1" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Published Post"
                                    :content "Content"
                                    :status "published"))
             (caught nil))
        (handler-case
            (lisp-blog.service.post:publish-draft post)
          ;; 親条件でキャッチ
          (lisp-blog.util.conditions:lisp-blog-error (e)
            (setf caught t)
            (ok (typep e 'lisp-blog.util.conditions:business-logic-error))))
        (ok (eq t caught)))))

  (testing "multiple-error-types-handling: 複数のエラータイプを個別にハンドリングできること"
    (with-empty-db
      (let* ((user (create-test-user :username "multiuser1" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Test Post"
                                    :content "Content"
                                    :status "published"))
             (validation-caught nil)
             (business-caught nil))

        ;; バリデーションエラーのキャッチ
        (handler-case
            (lisp-blog.service.post:create-post 1 "" "Content")
          (lisp-blog.util.conditions:validation-error (e)
            (setf validation-caught t))
          (lisp-blog.util.conditions:business-logic-error (e)
            (setf business-caught t)))
        (ok (eq t validation-caught))
        (ok (eq nil business-caught))

        ;; ビジネスロジックエラーのキャッチ
        (setf validation-caught nil
              business-caught nil)
        (handler-case
            (lisp-blog.service.post:publish-draft post)
          (lisp-blog.util.conditions:validation-error (e)
            (setf validation-caught t))
          (lisp-blog.util.conditions:business-logic-error (e)
            (setf business-caught t)))
        (ok (eq nil validation-caught))
        (ok (eq t business-caught)))))

  ;;; check-post-ownership のテスト

  (testing "check-post-ownership-valid-owner: 投稿の所有者が正しく判定されること"
    (with-empty-db
      (let* ((user (create-test-user :username "owneruser1" :password "password123"))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                    :title "Test Post"
                                    :content "Content")))
        (ok (lisp-blog.service.post:check-post-ownership
             post
             (lisp-blog.model.user:user-id user))))))

  (testing "check-post-ownership-invalid-owner: 投稿の所有者でない場合にNILが返されること"
    (with-empty-db
      (let* ((user1 (create-test-user :username "owneruser2" :password "password123"))
             (user2 (create-test-user :username "otheruser1" :password "password456"))
             (post (create-test-post (lisp-blog.model.user:user-id user1)
                                    :title "Test Post"
                                    :content "Content")))
        (ok (not (lisp-blog.service.post:check-post-ownership
                  post
                  (lisp-blog.model.user:user-id user2))))))))
