(in-package :lisp-blog-test)

;;; テスト用データベース管理

(defmacro with-empty-db (&body body)
  "完全に空のDBでテストを実行（高速なトランザクションロールバック方式）

   8層防御を実装し、トランザクション内でテストを実行します。
   テスト完了後は自動的にロールバックされるため、高速で安全です。

   使用例:
   (test my-test
     (with-empty-db
       (is (= 0 (length (mito:select-dao 'user))))))

   実装:
   - 内部で with-test-db マクロを使用
   - トランザクションロールバックによる高速化
   - 8層防御による安全性確保"
  `(with-test-db
     ,@body))

;;; テストデータ作成ヘルパー

(defun create-test-user (&key (username "testuser") (password "password123"))
  "テスト用ユーザーを作成

   username: ユーザー名（デフォルト: testuser）
   password: パスワード（デフォルト: password123）

   戻り値: userオブジェクト"
  (let ((hashed-password (lisp-blog.util.crypto:hash-password password)))
    (mito:create-dao 'lisp-blog.model.user:user
                     :username username
                     :password hashed-password)))

(defun create-test-post (user-id &key
                                  (title "Test Post")
                                  (content "Test Content")
                                  (status "draft"))
  "テスト用投稿を作成

   user-id: ユーザーID
   title: 投稿タイトル（デフォルト: Test Post）
   content: 投稿本文（デフォルト: Test Content）
   status: ステータス（デフォルト: draft）

   戻り値: postオブジェクト"
  (mito:create-dao 'lisp-blog.model.post:post
                   :user-id user-id
                   :title title
                   :content content
                   :status status))

(defun create-test-session (user)
  "テスト用セッションを作成

   user: userオブジェクト
   戻り値: セッションID文字列"
  (lisp-blog.middleware.session:create-session
   (lisp-blog.model.user:user-id user)))

