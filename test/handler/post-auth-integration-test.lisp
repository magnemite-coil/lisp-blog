(in-package :lisp-blog-test)

;;; ポストハンドラー認証統合テストスイート

(def-suite post-handler-auth-integration-test-suite
  :in lisp-blog-test-suite
  :description "ポストハンドラーの認証・認可統合テスト")

(in-suite post-handler-auth-integration-test-suite)

;;; テストヘルパー

(defun make-test-request (session-id &optional body-params)
  "テスト用のリクエストオブジェクトを作成

   引数:
   - session-id: セッションID
   - body-params: リクエストボディパラメータ

   戻り値: リクエストオブジェクト"
  (let ((cookies (when session-id
                   `(("session_id" . ,session-id)))))
    (list :cookies cookies
          :body-parameters body-params)))

(defun call-handler-with-request (handler-fn request params)
  "ハンドラーを実際のリクエストコンテキストで呼び出す

   引数:
   - handler-fn: ハンドラー関数
   - request: リクエストオブジェクト
   - params: パスパラメータ

   戻り値: ハンドラーのレスポンス"
  (let* ((caveman2:*request* request)
         (lack.request::*request-cookies-fn* (lambda (req)
                                               (getf req :cookies)))
         (lack.request::*request-body-parameters-fn* (lambda (req)
                                                       (getf req :body-parameters))))
    (funcall handler-fn params)))

(defun parse-response-json (response)
  "レスポンスからJSONを抽出してパース

   引数:
   - response: ハンドラーレスポンス (status headers body)

   戻り値: パースされたJSONデータ"
  (let ((body (third response)))
    (when (and body (listp body))
      (jonathan:parse (first body)))))

;;; create-post-handler のテスト

(test create-post-handler-without-auth
  "create-post-handler: 認証なしの場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((request (make-test-request nil
                                           '(("title" . "Test Post")
                                             ("content" . "Test Content"))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:create-post-handler
                          request
                          nil))
                (json (parse-response-json response)))
           ;; 401 Unauthorized が返ることを確認
           (is (= 401 (first response)))
           (is (equal nil (cdr (assoc "success" json :test #'string=)))
               "success should be false")
           (is (string= "Authentication required"
                       (cdr (assoc "error" json :test #'string=)))))
      (teardown-redis-for-test))))

(test create-post-handler-with-auth
  "create-post-handler: 認証ありの場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((user (create-test-user :username "testuser" :password "Test123!"))
                (session-id (create-session (user-id user)))
                (request (make-test-request session-id
                                           '(("title" . "Test Post")
                                             ("content" . "Test Content")
                                             ("status" . "draft"))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:create-post-handler
                          request
                          nil))
                (json (parse-response-json response)))
           ;; 201 Created が返ることを確認
           (is (= 201 (first response)))
           (is (eq t (cdr (assoc "success" json :test #'string=)))
               "success should be true")
           (let ((data (cdr (assoc "data" json :test #'string=))))
             (is (string= "Test Post" (cdr (assoc "title" data :test #'string=))))
             (is (string= "Test Content" (cdr (assoc "content" data :test #'string=))))
             (is (string= "draft" (cdr (assoc "status" data :test #'string=))))))
      (teardown-redis-for-test))))

(test create-post-handler-validation-error
  "create-post-handler: バリデーションエラーの場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((user (create-test-user :username "testuser" :password "Test123!"))
                (session-id (create-session (user-id user)))
                ;; titleがない不正なリクエスト
                (request (make-test-request session-id
                                           '(("content" . "Test Content"))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:create-post-handler
                          request
                          nil))
                (json (parse-response-json response)))
           ;; 400 Bad Request が返ることを確認
           (is (= 400 (first response)))
           (is (equal nil (cdr (assoc "success" json :test #'string=))))
           (is (search "Title and content are required"
                      (cdr (assoc "error" json :test #'string=)))))
      (teardown-redis-for-test))))

;;; update-post-handler のテスト

(test update-post-handler-without-auth
  "update-post-handler: 認証なしの場合"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((user (create-test-user :username "owner" :password "Test123!"))
                (post (create-test-post (user-id user) :title "Original"))
                (request (make-test-request nil
                                           '(("title" . "Updated")
                                             ("content" . "Updated Content"))))
                (params (list :|id| (write-to-string (lisp-blog.model.post:post-id post))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:update-post-handler
                          request
                          params))
                (json (parse-response-json response)))
           ;; 401 Unauthorized が返ることを確認
           (is (= 401 (first response)))
           (is (equal nil (cdr (assoc "success" json :test #'string=)))))
      (teardown-redis-for-test))))

(test update-post-handler-with-ownership
  "update-post-handler: 所有者による更新"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((user (create-test-user :username "owner" :password "Test123!"))
                (session-id (create-session (user-id user)))
                (post (create-test-post (user-id user) :title "Original"))
                (request (make-test-request session-id
                                           '(("title" . "Updated Title")
                                             ("content" . "Updated Content"))))
                (params (list :|id| (write-to-string (lisp-blog.model.post:post-id post))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:update-post-handler
                          request
                          params))
                (json (parse-response-json response)))
           ;; 200 OK が返ることを確認
           (is (= 200 (first response)))
           (is (eq t (cdr (assoc "success" json :test #'string=))))
           (let ((data (cdr (assoc "data" json :test #'string=))))
             (is (string= "Updated Title" (cdr (assoc "title" data :test #'string=))))
             (is (string= "Updated Content" (cdr (assoc "content" data :test #'string=))))))
      (teardown-redis-for-test))))

(test update-post-handler-without-ownership
  "update-post-handler: 非所有者による更新"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((owner (create-test-user :username "owner" :password "Test123!"))
                (other (create-test-user :username "other" :password "Test123!"))
                (session-id (create-session (user-id other)))
                (post (create-test-post (user-id owner) :title "Owner's Post"))
                (request (make-test-request session-id
                                           '(("title" . "Hacked")
                                             ("content" . "Hacked Content"))))
                (params (list :|id| (write-to-string (lisp-blog.model.post:post-id post))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:update-post-handler
                          request
                          params))
                (json (parse-response-json response)))
           ;; 403 Forbidden が返ることを確認
           (is (= 403 (first response)))
           (is (equal nil (cdr (assoc "success" json :test #'string=))))
           (is (search "permission" (cdr (assoc "error" json :test #'string=))
                      :test #'char-equal)))
      (teardown-redis-for-test))))

;;; delete-post-handler のテスト

(test delete-post-handler-with-ownership
  "delete-post-handler: 所有者による削除"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((user (create-test-user :username "owner" :password "Test123!"))
                (session-id (create-session (user-id user)))
                (post (create-test-post (user-id user) :title "To Delete"))
                (post-id-str (write-to-string (lisp-blog.model.post:post-id post)))
                (request (make-test-request session-id nil))
                (params (list :|id| post-id-str))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:delete-post-handler
                          request
                          params))
                (json (parse-response-json response)))
           ;; 200 OK が返ることを確認
           (is (= 200 (first response)))
           (is (eq t (cdr (assoc "success" json :test #'string=))))
           ;; 削除されたことを確認
           (is (null (lisp-blog.service.post:get-post-by-id (parse-integer post-id-str)))))
      (teardown-redis-for-test))))

(test delete-post-handler-without-ownership
  "delete-post-handler: 非所有者による削除"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((owner (create-test-user :username "owner" :password "Test123!"))
                (other (create-test-user :username "other" :password "Test123!"))
                (session-id (create-session (user-id other)))
                (post (create-test-post (user-id owner) :title "Owner's Post"))
                (request (make-test-request session-id nil))
                (params (list :|id| (write-to-string (lisp-blog.model.post:post-id post))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:delete-post-handler
                          request
                          params))
                (json (parse-response-json response)))
           ;; 403 Forbidden が返ることを確認
           (is (= 403 (first response)))
           (is (equal nil (cdr (assoc "success" json :test #'string=)))))
      (teardown-redis-for-test))))

;;; list-posts-handler のテスト

(test list-posts-handler-draft-without-auth
  "list-posts-handler: 下書き一覧を認証なしで取得"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((request (make-test-request nil nil))
                ;; クエリパラメータをモック
                (lack.request::*request-parameters-fn* (lambda (req)
                                                         '(("status" . "draft"))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:list-posts-handler
                          request
                          nil))
                (json (parse-response-json response)))
           ;; 401 Unauthorized が返ることを確認（下書きは認証必須）
           (is (= 401 (first response)))
           (is (equal nil (cdr (assoc "success" json :test #'string=)))))
      (teardown-redis-for-test))))

(test list-posts-handler-draft-with-auth
  "list-posts-handler: 下書き一覧を認証ありで取得"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((user (create-test-user :username "testuser" :password "Test123!"))
                (session-id (create-session (user-id user)))
                ;; 下書きを作成
                (draft1 (create-test-post (user-id user) :title "Draft 1" :status "draft"))
                (draft2 (create-test-post (user-id user) :title "Draft 2" :status "draft"))
                ;; 他のユーザーの下書き（見えないはず）
                (other-user (create-test-user :username "other" :password "Test123!"))
                (other-draft (create-test-post (user-id other-user) :title "Other's Draft" :status "draft"))
                (request (make-test-request session-id nil))
                (lack.request::*request-parameters-fn* (lambda (req)
                                                         '(("status" . "draft"))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:list-posts-handler
                          request
                          nil))
                (json (parse-response-json response)))
           ;; 200 OK が返ることを確認
           (is (= 200 (first response)))
           (is (eq t (cdr (assoc "success" json :test #'string=))))
           (let ((data (cdr (assoc "data" json :test #'string=))))
             ;; 自分の下書きのみが返ることを確認
             (is (= 2 (length data)))
             (is (member "Draft 1" data
                        :key (lambda (p) (cdr (assoc "title" p :test #'string=)))
                        :test #'string=))
             (is (member "Draft 2" data
                        :key (lambda (p) (cdr (assoc "title" p :test #'string=)))
                        :test #'string=))
             ;; 他人の下書きは含まれない
             (is (not (member "Other's Draft" data
                             :key (lambda (p) (cdr (assoc "title" p :test #'string=)))
                             :test #'string=)))))
      (teardown-redis-for-test))))

(test list-posts-handler-published-without-auth
  "list-posts-handler: 公開記事一覧を認証なしで取得"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let* ((user1 (create-test-user :username "user1" :password "Test123!"))
                (user2 (create-test-user :username "user2" :password "Test123!"))
                ;; 公開記事を作成
                (pub1 (create-test-post (user-id user1) :title "Public 1" :status "published"))
                (pub2 (create-test-post (user-id user2) :title "Public 2" :status "published"))
                ;; 下書き（含まれないはず）
                (draft (create-test-post (user-id user1) :title "Draft" :status "draft"))
                (request (make-test-request nil nil))
                (lack.request::*request-parameters-fn* (lambda (req)
                                                         '(("status" . "published"))))
                (response (call-handler-with-request
                          #'lisp-blog.handler.post:list-posts-handler
                          request
                          nil))
                (json (parse-response-json response)))
           ;; 200 OK が返ることを確認（公開記事は認証不要）
           (is (= 200 (first response)))
           (is (eq t (cdr (assoc "success" json :test #'string=))))
           (let ((data (cdr (assoc "data" json :test #'string=))))
             ;; 公開記事のみが返ることを確認
             (is (= 2 (length data)))
             (is (member "Public 1" data
                        :key (lambda (p) (cdr (assoc "title" p :test #'string=)))
                        :test #'string=))
             (is (member "Public 2" data
                        :key (lambda (p) (cdr (assoc "title" p :test #'string=)))
                        :test #'string=))))
      (teardown-redis-for-test))))

;;; エラーハンドリングの統合テスト

(test error-handling-consistency
  "全ハンドラーのエラーハンドリング一貫性"
  (with-empty-db
    (setup-redis-for-test)
    (unwind-protect
         (let ((handlers (list #'lisp-blog.handler.post:create-post-handler
                              #'lisp-blog.handler.post:update-post-handler
                              #'lisp-blog.handler.post:delete-post-handler
                              #'lisp-blog.handler.post:publish-post-handler
                              #'lisp-blog.handler.post:unpublish-post-handler)))
           ;; 各ハンドラーが認証なしで401を返すことを確認
           (dolist (handler handlers)
             (let* ((request (make-test-request nil nil))
                    (params (when (member handler
                                        (list #'lisp-blog.handler.post:update-post-handler
                                              #'lisp-blog.handler.post:delete-post-handler
                                              #'lisp-blog.handler.post:publish-post-handler
                                              #'lisp-blog.handler.post:unpublish-post-handler))
                             (list :|id| "1")))
                    (response (call-handler-with-request handler request params)))
               ;; 401 Unauthorized が返ることを確認
               (is (= 401 (first response))
                   (format nil "~A should return 401 without auth" handler)))))
      (teardown-redis-for-test))))