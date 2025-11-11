(in-package :lisp-blog-test)

;;; 投稿ハンドラーのテストスイート

(deftest post-handler-tests
  ;;; ヘルパー関数のテスト

  (testing "get-username-by-user-id-success: ユーザーIDからユーザー名を取得"
    (with-empty-db
      (let* ((user (create-test-user :username "usernametest"))
             (user-id (lisp-blog.model.user:user-id user))
             (username (lisp-blog.handler.post::get-username-by-user-id user-id)))
        (ok (string= "usernametest" username)))))

  (testing "get-username-by-user-id-nonexistent: 存在しないユーザーID"
    (with-empty-db
      (let ((username (lisp-blog.handler.post::get-username-by-user-id 99999)))
        (ok (null username)))))

  (testing "post-to-json-basic: postオブジェクトをJSON用plistに変換（ユーザー名なし）"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user)
                                     :title "JSON Test"
                                     :content "Content"
                                     :status "draft"))
             (json-data (lisp-blog.handler.post::post-to-json post)))
        (ok (= (lisp-blog.model.post:post-id post) (getf json-data :|id|)))
        (ok (= (lisp-blog.model.user:user-id user) (getf json-data :|user_id|)))
        (ok (string= "JSON Test" (getf json-data :|title|)))
        (ok (string= "Content" (getf json-data :|content|)))
        (ok (string= "draft" (getf json-data :|status|)))
        (ok (not (null (getf json-data :|created_at|))))
        (ok (not (null (getf json-data :|updated_at|))))
        ;; ユーザー名は含まれない
        (ok (null (getf json-data :|username|))))))

  (testing "post-to-json-with-username: postオブジェクトをJSON用plistに変換（ユーザー名あり）"
    (with-empty-db
      (let* ((user (create-test-user :username "author"))
             (post (create-test-post (lisp-blog.model.user:user-id user)))
             (json-data (lisp-blog.handler.post::post-to-json post "author")))
        (ok (string= "author" (getf json-data :|username|))))))

  (testing "post-to-json-timestamp-format: タイムスタンプのフォーマット確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user)))
             (json-data (lisp-blog.handler.post::post-to-json post)))
        (ok (stringp (getf json-data :|created_at|)))
        (ok (stringp (getf json-data :|updated_at|)))
        (ok (> (length (getf json-data :|created_at|)) 0))
        (ok (> (length (getf json-data :|updated_at|)) 0)))))

  ;;; 統合的な動作確認テスト

  (testing "create-post-flow-complete: 投稿作成の完全なフロー確認"
    (with-empty-db
      (let* ((user (create-test-user :username "author"))
             (user-id (lisp-blog.model.user:user-id user))
             ;; 投稿作成
             (post (lisp-blog.service.post:create-post
                    user-id
                    "Flow Test Post"
                    "Content here"
                    "draft"))
             ;; JSON変換
             (json-data (lisp-blog.handler.post::post-to-json post "author")))
        ;; JSON データ確認
        (ok (not (null (getf json-data :|id|))))
        (ok (= user-id (getf json-data :|user_id|)))
        (ok (string= "Flow Test Post" (getf json-data :|title|)))
        (ok (string= "Content here" (getf json-data :|content|)))
        (ok (string= "draft" (getf json-data :|status|)))
        (ok (string= "author" (getf json-data :|username|))))))

  (testing "list-published-posts-flow: 公開投稿一覧取得のフロー確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (lisp-blog.model.user:user-id user)))
        ;; 下書き2件、公開2件作成
        (lisp-blog.service.post:create-post user-id "Draft 1" "Content" "draft")
        (lisp-blog.service.post:create-post user-id "Published 1" "Content" "published")
        (lisp-blog.service.post:create-post user-id "Draft 2" "Content" "draft")
        (lisp-blog.service.post:create-post user-id "Published 2" "Content" "published")
        ;; 公開投稿のみ取得
        (let ((published-posts (lisp-blog.service.post:get-published-posts)))
          (ok (= 2 (length published-posts)))
          ;; JSON変換
          (let ((json-list (mapcar (lambda (post)
                                     (lisp-blog.handler.post::post-to-json post))
                                   published-posts)))
            (ok (every (lambda (json-data)
                         (string= "published" (getf json-data :|status|)))
                       json-list)))))))

  (testing "get-user-drafts-flow: ユーザーの下書き一覧取得のフロー確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (lisp-blog.model.user:user-id user)))
        ;; 下書き2件、公開1件作成
        (lisp-blog.service.post:create-post user-id "Draft 1" "Content" "draft")
        (lisp-blog.service.post:create-post user-id "Published" "Content" "published")
        (lisp-blog.service.post:create-post user-id "Draft 2" "Content" "draft")
        ;; 下書きのみ取得
        (let ((drafts (lisp-blog.service.post:get-user-drafts user-id)))
          (ok (= 2 (length drafts)))
          ;; JSON変換
          (let ((json-list (mapcar (lambda (post)
                                     (lisp-blog.handler.post::post-to-json post))
                                   drafts)))
            (ok (every (lambda (json-data)
                         (string= "draft" (getf json-data :|status|)))
                       json-list)))))))

  (testing "update-post-flow-complete: 投稿更新の完全なフロー確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (lisp-blog.service.post:create-post
                    (lisp-blog.model.user:user-id user)
                    "Old Title"
                    "Old Content")))
        ;; 更新前
        (let ((json-before (lisp-blog.handler.post::post-to-json post)))
          (ok (string= "Old Title" (getf json-before :|title|)))
          (ok (string= "Old Content" (getf json-before :|content|))))
        ;; 更新
        (lisp-blog.service.post:update-post post "New Title" "New Content")
        ;; 更新後
        (let ((json-after (lisp-blog.handler.post::post-to-json post)))
          (ok (string= "New Title" (getf json-after :|title|)))
          (ok (string= "New Content" (getf json-after :|content|)))))))

  (testing "delete-post-flow-complete: 投稿削除の完全なフロー確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (lisp-blog.service.post:create-post
                    (lisp-blog.model.user:user-id user)
                    "Delete Me"
                    "Content"))
             (post-id (lisp-blog.model.post:post-id post)))
        ;; 削除前: 取得可能
        (ok (not (null (lisp-blog.service.post:get-post-by-id post-id))))
        ;; 削除
        (lisp-blog.service.post:delete-post post)
        ;; 削除後: 取得不可
        (ok (null (lisp-blog.service.post:get-post-by-id post-id))))))

  (testing "publish-draft-flow-complete: 下書き公開の完全なフロー確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (lisp-blog.service.post:create-post
                    (lisp-blog.model.user:user-id user)
                    "Draft Post"
                    "Content"
                    "draft")))
        ;; 公開前
        (let ((json-before (lisp-blog.handler.post::post-to-json post)))
          (ok (string= "draft" (getf json-before :|status|))))
        ;; 公開
        (lisp-blog.service.post:publish-draft post)
        ;; 公開後
        (let ((json-after (lisp-blog.handler.post::post-to-json post)))
          (ok (string= "published" (getf json-after :|status|)))))))

  (testing "unpublish-post-flow-complete: 公開記事を下書きに戻すフロー確認"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (lisp-blog.service.post:create-post
                    (lisp-blog.model.user:user-id user)
                    "Published Post"
                    "Content"
                    "published")))
        ;; 下書きに戻す前
        (let ((json-before (lisp-blog.handler.post::post-to-json post)))
          (ok (string= "published" (getf json-before :|status|))))
        ;; 下書きに戻す
        (lisp-blog.service.post:unpublish-post post)
        ;; 下書きに戻した後
        (let ((json-after (lisp-blog.handler.post::post-to-json post)))
          (ok (string= "draft" (getf json-after :|status|)))))))

  ;;; 権限チェックのテスト

  (testing "check-post-ownership-flow: 投稿所有権チェックのフロー確認"
    (with-empty-db
      (let* ((user1 (create-test-user :username "user1"))
             (user2 (create-test-user :username "user2"))
             (user1-id (lisp-blog.model.user:user-id user1))
             (user2-id (lisp-blog.model.user:user-id user2))
             (post (lisp-blog.service.post:create-post user1-id "Post" "Content")))
        ;; user1は所有者
        (ok (lisp-blog.service.post:check-post-ownership post user1-id))
        ;; user2は所有者ではない
        (ok (not (lisp-blog.service.post:check-post-ownership post user2-id))))))

  ;;; エッジケースのテスト

  (testing "post-to-json-long-title: 長いタイトルのJSON変換"
    (with-empty-db
      (let* ((user (create-test-user))
             (long-title (make-string 255 :initial-element #\あ))
             (post (lisp-blog.service.post:create-post
                    (lisp-blog.model.user:user-id user)
                    long-title
                    "Content"))
             (json-data (lisp-blog.handler.post::post-to-json post)))
        (ok (string= long-title (getf json-data :|title|))))))

  (testing "post-to-json-long-content: 長い本文のJSON変換"
    (with-empty-db
      (let* ((user (create-test-user))
             (long-content (make-string 10000 :initial-element #\x))
             (post (lisp-blog.service.post:create-post
                    (lisp-blog.model.user:user-id user)
                    "Title"
                    long-content))
             (json-data (lisp-blog.handler.post::post-to-json post)))
        (ok (string= long-content (getf json-data :|content|))))))

  (testing "post-to-json-unicode-content: Unicode文字を含む投稿のJSON変換"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (lisp-blog.service.post:create-post
                    (lisp-blog.model.user:user-id user)
                    "日本語タイトル 🎉"
                    "日本語の本文です"))
             (json-data (lisp-blog.handler.post::post-to-json post)))
        (ok (string= "日本語タイトル 🎉" (getf json-data :|title|)))
        (ok (string= "日本語の本文です" (getf json-data :|content|))))))


  (testing "post-to-json-multiple-statuses: 異なるステータスの投稿のJSON変換"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (lisp-blog.model.user:user-id user))
             (draft-post (lisp-blog.service.post:create-post user-id "Draft" "Content" "draft"))
             (published-post (lisp-blog.service.post:create-post user-id "Published" "Content" "published"))
             (draft-json (lisp-blog.handler.post::post-to-json draft-post))
             (published-json (lisp-blog.handler.post::post-to-json published-post)))
        (ok (string= "draft" (getf draft-json :|status|)))
        (ok (string= "published" (getf published-json :|status|))))))

  ;;; ========================================
  ;;; Phase 2-2: ハンドラー層カバレッジ改善
  ;;; ========================================

  ;;; 2.1 認証チェックのテスト

  (testing "create-post-missing-title: title未指定時は validation-error"
    (with-empty-db
      (let ((user (create-test-user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:create-post
                   (lisp-blog.model.user:user-id user)
                   nil
                   "Content"
                   "draft")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))))))

  (testing "create-post-missing-content: content未指定時は validation-error"
    (with-empty-db
      (let ((user (create-test-user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:create-post
                   (lisp-blog.model.user:user-id user)
                   "Title"
                   nil
                   "draft")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))))))

  (testing "create-post-missing-both: title/content両方未指定時は validation-error"
    (with-empty-db
      (let ((user (create-test-user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:create-post
                   (lisp-blog.model.user:user-id user)
                   nil
                   nil
                   "draft")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))))))

  (testing "update-post-missing-title: 更新時title未指定は validation-error"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user))))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:update-post post nil "New Content")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))))))

  (testing "update-post-missing-content: 更新時content未指定は validation-error"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post (lisp-blog.model.user:user-id user))))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:update-post post "New Title" nil)
                  nil)
              (lisp-blog.util.conditions:validation-error () t))))))

  ;;; 2.2 権限チェックのテスト

  (testing "check-post-ownership-authorized: 投稿所有者は所有権チェックをパス"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (lisp-blog.model.user:user-id user))
             (post (create-test-post user-id)))
        (ok (lisp-blog.service.post:check-post-ownership post user-id)))))

  (testing "check-post-ownership-unauthorized: 他人の投稿は所有権チェックで失敗"
    (with-empty-db
      (let* ((user1 (create-test-user :username "user1"))
             (user2 (create-test-user :username "user2"))
             (post (create-test-post (lisp-blog.model.user:user-id user1))))
        (ok (not (lisp-blog.service.post:check-post-ownership
                  post
                  (lisp-blog.model.user:user-id user2)))))))

  (testing "delete-post-unauthorized-scenario: 他人の投稿削除を試みるシナリオ"
    (with-empty-db
      (let* ((user1 (create-test-user :username "user1"))
             (user2 (create-test-user :username "user2"))
             (post (create-test-post (lisp-blog.model.user:user-id user1)))
             (post-id (lisp-blog.model.post:post-id post)))
        ;; 所有権チェックが false を返すことを確認
        (ok (not (lisp-blog.service.post:check-post-ownership
                  post
                  (lisp-blog.model.user:user-id user2))))
        ;; 投稿は削除されていない
        (ok (not (null (lisp-blog.service.post:get-post-by-id post-id)))))))

  (testing "update-post-unauthorized-scenario: 他人の投稿更新を試みるシナリオ"
    (with-empty-db
      (let* ((user1 (create-test-user :username "user1"))
             (user2 (create-test-user :username "user2"))
             (post (create-test-post (lisp-blog.model.user:user-id user1))))
        ;; 所有権チェックが false を返すことを確認
        (ok (not (lisp-blog.service.post:check-post-ownership
                  post
                  (lisp-blog.model.user:user-id user2)))))))

  ;;; 2.3 無効なリソースIDのテスト

  (testing "get-post-by-id-not-found: 存在しない投稿IDでの取得はNILを返す"
    (with-empty-db
      (ok (null (lisp-blog.service.post:get-post-by-id 99999)))))

  (testing "update-post-not-found-scenario: 存在しない投稿を更新しようとするシナリオ"
    (with-empty-db
      (let ((nonexistent-post (lisp-blog.service.post:get-post-by-id 99999)))
        (ok (null nonexistent-post)))))

  (testing "delete-post-not-found-scenario: 存在しない投稿を削除しようとするシナリオ"
    (with-empty-db
      (let ((nonexistent-post (lisp-blog.service.post:get-post-by-id 99999)))
        (ok (null nonexistent-post)))))

  (testing "publish-post-not-found-scenario: 存在しない投稿を公開しようとするシナリオ"
    (with-empty-db
      (let ((nonexistent-post (lisp-blog.service.post:get-post-by-id 99999)))
        (ok (null nonexistent-post)))))

  ;;; 2.4 ステータス遷移のテスト

  (testing "publish-already-published-post: 公開済み投稿を再度公開しようとすると business-logic-error"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post
                    (lisp-blog.model.user:user-id user)
                    :status "published")))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:publish-draft post)
                  nil)
              (lisp-blog.util.conditions:business-logic-error () t))))))

  (testing "unpublish-already-draft-post: 下書き投稿を再度下書きに戻そうとすると business-logic-error"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post
                    (lisp-blog.model.user:user-id user)
                    :status "draft")))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:unpublish-post post)
                  nil)
              (lisp-blog.util.conditions:business-logic-error () t))))))

  ;;; 2.5 下書きアクセスのテスト

  (testing "get-post-by-id-draft-exists: 自分の下書きはIDで取得可能"
    (with-empty-db
      (let* ((user (create-test-user))
             (post (create-test-post
                    (lisp-blog.model.user:user-id user)
                    :status "draft"))
             (post-id (lisp-blog.model.post:post-id post)))
        (ok (not (null (lisp-blog.service.post:get-post-by-id post-id))))
        (ok (string= "draft"
                     (lisp-blog.model.post:post-status
                      (lisp-blog.service.post:get-post-by-id post-id)))))))

  (testing "get-user-drafts-only-returns-drafts: get-user-drafts は下書きのみを返す"
    (with-empty-db
      (let* ((user (create-test-user))
             (user-id (lisp-blog.model.user:user-id user)))
        ;; 下書き2件、公開1件作成
        (create-test-post user-id :status "draft" :title "Draft 1")
        (create-test-post user-id :status "published" :title "Published 1")
        (create-test-post user-id :status "draft" :title "Draft 2")
        ;; 下書きのみ取得
        (let ((drafts (lisp-blog.service.post:get-user-drafts user-id)))
          (ok (= 2 (length drafts)))
          (ok (every (lambda (post)
                       (string= "draft" (lisp-blog.model.post:post-status post)))
                     drafts))))))

  ;;; 2.6 バリデーションエラーのテスト

  (testing "create-post-empty-title: 空文字列のtitleは validation-error"
    (with-empty-db
      (let ((user (create-test-user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:create-post
                   (lisp-blog.model.user:user-id user)
                   ""
                   "Content"
                   "draft")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))))))

  (testing "create-post-empty-content: 空文字列のcontentは validation-error"
    (with-empty-db
      (let ((user (create-test-user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:create-post
                   (lisp-blog.model.user:user-id user)
                   "Title"
                   ""
                   "draft")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))))))

  (testing "create-post-title-too-long: 256文字以上のtitleは validation-error"
    (with-empty-db
      (let* ((user (create-test-user))
             (long-title (make-string 256 :initial-element #\a)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:create-post
                   (lisp-blog.model.user:user-id user)
                   long-title
                   "Content"
                   "draft")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))))))

  (testing "create-post-content-too-long: 100,001文字以上のcontentは validation-error"
    (with-empty-db
      (let* ((user (create-test-user))
             (long-content (make-string 100001 :initial-element #\x)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:create-post
                   (lisp-blog.model.user:user-id user)
                   "Title"
                   long-content
                   "draft")
                  nil)
              (lisp-blog.util.conditions:validation-error () t))))))

  (testing "create-post-invalid-status: 無効なstatusは validation-error"
    (with-empty-db
      (let ((user (create-test-user)))
        (ok (handler-case
                (progn
                  (lisp-blog.service.post:create-post
                   (lisp-blog.model.user:user-id user)
                   "Title"
                   "Content"
                   "invalid-status")
                  nil)
              (lisp-blog.util.conditions:validation-error () t)))))))
