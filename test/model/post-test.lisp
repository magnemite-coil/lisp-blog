(in-package :lisp-blog-test)

;;; Postモデルのテストスイート

(deftest post-model-tests
  ;;; 投稿作成のテスト

  (testing "create-post-basic: 基本的な投稿作成"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (mito:create-dao 'lisp-blog.model.post:post
                                    :user-id (lisp-blog.model.user:user-id user)
                                    :title "Test Post"
                                    :content "This is a test post."
                                    :status "draft")))
        (ok (not (null post)))
        (ok (not (null (lisp-blog.model.post:post-id post))))
        (ok (= (lisp-blog.model.user:user-id user)
               (lisp-blog.model.post:post-user-id post)))
        (ok (string= "Test Post" (lisp-blog.model.post:post-title post)))
        (ok (string= "This is a test post." (lisp-blog.model.post:post-content post)))
        (ok (string= "draft" (lisp-blog.model.post:post-status post))))))

  (testing "create-post-with-timestamps: タイムスタンプ付き投稿作成"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user))))
        (ok (not (null (lisp-blog.model.post:post-created-at post))))
        (ok (not (null (lisp-blog.model.post:post-updated-at post)))))))

  (testing "create-post-default-status: デフォルトステータス（draft）の確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (mito:create-dao 'lisp-blog.model.post:post
                                    :user-id (lisp-blog.model.user:user-id user)
                                    :title "Draft Post"
                                    :content "Content")))
        ;; statusを指定しない場合、デフォルトは "draft"
        (ok (string= "draft" (lisp-blog.model.post:post-status post))))))

  (testing "create-post-published: 公開ステータスの投稿作成"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :status "published")))
        (ok (string= "published" (lisp-blog.model.post:post-status post))))))

  (testing "create-multiple-posts: 複数投稿の作成"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (lisp-blog.model.user:user-id user))
             (post1 (create-test-post user-id :title "Post 1"))
             (post2 (create-test-post user-id :title "Post 2"))
             (post3 (create-test-post user-id :title "Post 3")))
        (ok (not (= (lisp-blog.model.post:post-id post1)
                    (lisp-blog.model.post:post-id post2))))
        (ok (not (= (lisp-blog.model.post:post-id post2)
                    (lisp-blog.model.post:post-id post3)))))))

  (testing "create-posts-by-different-users: 異なるユーザーの投稿作成"
    (with-empty-db
      (let* ((user1 (create-test-user :username "user1"))
             (user2 (create-test-user :username "user2"))
             (post1 (create-test-post (lisp-blog.model.user:user-id user1)))
             (post2 (create-test-post (lisp-blog.model.user:user-id user2))))
        (ok (= (lisp-blog.model.user:user-id user1)
               (lisp-blog.model.post:post-user-id post1)))
        (ok (= (lisp-blog.model.user:user-id user2)
               (lisp-blog.model.post:post-user-id post2)))
        (ok (not (= (lisp-blog.model.post:post-user-id post1)
                    (lisp-blog.model.post:post-user-id post2)))))))

  ;;; 投稿検索のテスト

  (testing "find-post-by-id: IDで投稿を検索"
    (with-empty-db
      (let* ((user (create-test-user))
             (created-post (create-test-post (lisp-blog.model.user:user-id user)
                                             :title "Find Me"))
             (post-id (lisp-blog.model.post:post-id created-post))
             (found-post (mito:find-dao 'lisp-blog.model.post:post :id post-id)))
        (ok (not (null found-post)))
        (ok (= post-id (lisp-blog.model.post:post-id found-post)))
        (ok (string= "Find Me" (lisp-blog.model.post:post-title found-post))))))

  (testing "find-post-nonexistent-id: 存在しないIDでの検索"
    (with-empty-db
      (let ((post (mito:find-dao 'lisp-blog.model.post:post :id 99999)))
        (ok (null post)))))

  (testing "select-all-posts: 全投稿の取得"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (lisp-blog.model.user:user-id user)))
        (create-test-post user-id :title "Post 1")
        (create-test-post user-id :title "Post 2")
        (create-test-post user-id :title "Post 3")
        (let ((posts (mito:select-dao 'lisp-blog.model.post:post)))
          (ok (= 3 (length posts)))))))

  (testing "select-posts-by-user: ユーザーIDで投稿を検索"
    (with-empty-db
      (let* ((user1 (create-test-user :username "user1"))
             (user2 (create-test-user :username "user2"))
             (user1-id (lisp-blog.model.user:user-id user1))
             (user2-id (lisp-blog.model.user:user-id user2)))
        (create-test-post user1-id :title "User1 Post 1")
        (create-test-post user1-id :title "User1 Post 2")
        (create-test-post user2-id :title "User2 Post 1")
        (let ((user1-posts (mito:select-dao 'lisp-blog.model.post:post
                             (sxql:where (:= :user-id user1-id)))))
          (ok (= 2 (length user1-posts)))
          (ok (every (lambda (post)
                       (= user1-id (lisp-blog.model.post:post-user-id post)))
                     user1-posts))))))

  (testing "select-posts-by-status: ステータスで投稿を検索"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (lisp-blog.model.user:user-id user)))
        (create-test-post user-id :status "draft")
        (create-test-post user-id :status "draft")
        (create-test-post user-id :status "published")
        (let ((draft-posts (mito:select-dao 'lisp-blog.model.post:post
                             (sxql:where (:= :status "draft")))))
          (ok (= 2 (length draft-posts)))
          (ok (every (lambda (post)
                       (string= "draft" (lisp-blog.model.post:post-status post)))
                     draft-posts))))))

  ;;; 投稿更新のテスト

  (testing "update-post-title: 投稿タイトルの更新"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :title "Old Title")))
        (setf (lisp-blog.model.post:post-title post) "New Title")
        (mito:save-dao post)
        (let ((updated-post (mito:find-dao 'lisp-blog.model.post:post
                                           :id (lisp-blog.model.post:post-id post))))
          (ok (string= "New Title" (lisp-blog.model.post:post-title updated-post)))))))

  (testing "update-post-content: 投稿本文の更新"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :content "Old content")))
        (setf (lisp-blog.model.post:post-content post) "New content")
        (mito:save-dao post)
        (let ((updated-post (mito:find-dao 'lisp-blog.model.post:post
                                           :id (lisp-blog.model.post:post-id post))))
          (ok (string= "New content" (lisp-blog.model.post:post-content updated-post)))))))

  (testing "update-post-status: 投稿ステータスの更新（下書き→公開）"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :status "draft")))
        (ok (string= "draft" (lisp-blog.model.post:post-status post)))
        (setf (lisp-blog.model.post:post-status post) "published")
        (mito:save-dao post)
        (let ((updated-post (mito:find-dao 'lisp-blog.model.post:post
                                           :id (lisp-blog.model.post:post-id post))))
          (ok (string= "published" (lisp-blog.model.post:post-status updated-post)))))))

  ;;; 投稿削除のテスト

  (testing "delete-post: 投稿の削除"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user)))
             (post-id (lisp-blog.model.post:post-id post)))
        (mito:delete-dao post)
        (let ((found-post (mito:find-dao 'lisp-blog.model.post:post :id post-id)))
          (ok (null found-post))))))

  (testing "delete-post-count: 投稿削除後のカウント確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (lisp-blog.model.user:user-id user)))
        (create-test-post user-id :title "Post 1")
        (let ((post2 (create-test-post user-id :title "Post 2")))
          (ok (= 2 (length (mito:select-dao 'lisp-blog.model.post:post))))
          (mito:delete-dao post2)
          (ok (= 1 (length (mito:select-dao 'lisp-blog.model.post:post))))))))

  ;;; エッジケースのテスト

  (testing "create-post-long-title: 長いタイトル（255文字）"
    (with-empty-db
      (let* ((user (create-test-user))
             (long-title (make-string 255 :initial-element #\あ))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :title long-title)))
        (ok (string= long-title (lisp-blog.model.post:post-title post))))))

  (testing "create-post-long-content: 長い本文（10000文字）"
    (with-empty-db
      (let* ((user (create-test-user))
             (long-content (make-string 10000 :initial-element #\x))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :content long-content)))
        (ok (string= long-content (lisp-blog.model.post:post-content post))))))

  (testing "create-post-unicode-title: Unicode文字を含むタイトル"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :title "日本語タイトル 🎉")))
        (ok (string= "日本語タイトル 🎉" (lisp-blog.model.post:post-title post))))))

  (testing "create-post-markdown-content: Markdown形式の本文"
    (with-empty-db
      (let* ((user (create-test-user))
             (markdown-content "# Heading\n\n**Bold** and *italic*\n\n- List item 1\n- List item 2")
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :content markdown-content)))
        (ok (string= markdown-content (lisp-blog.model.post:post-content post))))))

  (testing "create-post-empty-content: 空本文の投稿"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :content "")))
        (ok (string= "" (lisp-blog.model.post:post-content post)))))))
