(in-package :cl-user)
(defpackage lisp-blog-test.util.env
  (:use :cl :fiveam)
  (:import-from :lisp-blog.util.env
                :load-env
                :get-env
                :parse-env-line
                :trim-string
                :get-google-client-id
                :get-google-client-secret
                :get-google-redirect-uri
                :*env-vars*)
  (:export :env-util-tests))
(in-package :lisp-blog-test.util.env)

(def-suite env-util-tests
  :in lisp-blog-test:lisp-blog-test-suite
  :description "環境変数管理ユーティリティのテスト")

(in-suite env-util-tests)

;;; ヘルパー関数

(defun create-test-env-file (file-path content)
  "テスト用の.envファイルを作成する"
  (ensure-directories-exist file-path)
  (with-open-file (stream file-path
                          :direction :output
                          :if-exists :supersede
                          :if-does-not-exist :create)
    (write-string content stream)))

(defun delete-test-env-file (file-path)
  "テスト用の.envファイルを削除する"
  (when (probe-file file-path)
    (delete-file file-path)))

(defun clear-env-vars ()
  "環境変数ハッシュテーブルをクリアする"
  (clrhash lisp-blog.util.env::*env-vars*))

;;; A. trim-string関数のテスト

(test trim-string-with-spaces
  "前後の空白を削除"
  (is (string= "hello" (trim-string "  hello  "))))

(test trim-string-with-tabs
  "前後のタブを削除"
  (is (string= "world" (trim-string "	world	"))))

(test trim-string-with-newlines
  "前後の改行を削除"
  (is (string= "test" (trim-string "
test
"))))

(test trim-string-empty
  "空文字列はそのまま"
  (is (string= "" (trim-string ""))))

;;; B. parse-env-line関数のテスト

(test parse-env-line-normal
  "正常系: KEY=VALUE形式"
  (let ((result (parse-env-line "FOO=bar")))
    (is (consp result))
    (is (string= "FOO" (car result)))
    (is (string= "bar" (cdr result)))))

(test parse-env-line-with-equals-in-value
  "値に=を含む場合"
  (let ((result (parse-env-line "URL=https://example.com?foo=bar")))
    (is (string= "URL" (car result)))
    (is (string= "https://example.com?foo=bar" (cdr result)))))

(test parse-env-line-with-spaces
  "前後に空白がある場合"
  (let ((result (parse-env-line "  KEY = value  ")))
    (is (string= "KEY" (car result)))
    (is (string= "value" (cdr result)))))

(test parse-env-line-empty-value
  "値が空の場合"
  (let ((result (parse-env-line "EMPTY=")))
    ;; 値が空の場合はNILを返す（実装の仕様）
    (is (null result))))

(test parse-env-line-comment
  "コメント行はNILを返す"
  (is (null (parse-env-line "# This is a comment"))))

(test parse-env-line-empty-line
  "空行はNILを返す"
  (is (null (parse-env-line ""))))

(test parse-env-line-no-equals
  "=を含まない行はNILを返す"
  (is (null (parse-env-line "INVALID LINE"))))

(test parse-env-line-unicode
  "Unicode文字を含む値"
  (let ((result (parse-env-line "NAME=こんにちは")))
    (is (string= "NAME" (car result)))
    (is (string= "こんにちは" (cdr result)))))

;;; C. load-env関数のテスト

(test load-env-normal-file
  "正常系: .envファイルが存在する場合"
  (let ((test-file "/tmp/lisp-blog-test-env-normal.env"))
    (unwind-protect
         (progn
           (clear-env-vars)
           (create-test-env-file test-file "KEY1=value1
KEY2=value2")
           (is-true (load-env test-file))
           (is (string= "value1" (gethash "KEY1" *env-vars*)))
           (is (string= "value2" (gethash "KEY2" *env-vars*))))
      (delete-test-env-file test-file)
      (clear-env-vars))))

(test load-env-file-not-found
  "異常系: ファイルが存在しない"
  (clear-env-vars)
  (let ((result (load-env "/tmp/non-existent-file.env")))
    ;; ファイルが存在しない場合はNILを返す
    (is (null result)))
  (clear-env-vars))

(test load-env-empty-file
  "エッジケース: 空ファイル"
  (let ((test-file "/tmp/lisp-blog-test-env-empty.env"))
    (unwind-protect
         (progn
           (clear-env-vars)
           (create-test-env-file test-file "")
           (is-true (load-env test-file))
           (is (zerop (hash-table-count *env-vars*))))
      (delete-test-env-file test-file)
      (clear-env-vars))))

(test load-env-comment-only
  "エッジケース: コメント行のみ"
  (let ((test-file "/tmp/lisp-blog-test-env-comment.env"))
    (unwind-protect
         (progn
           (clear-env-vars)
           (create-test-env-file test-file "# Comment only
# Another comment")
           (is-true (load-env test-file))
           (is (zerop (hash-table-count *env-vars*))))
      (delete-test-env-file test-file)
      (clear-env-vars))))

(test load-env-with-empty-lines
  "エッジケース: 空行を含む"
  (let ((test-file "/tmp/lisp-blog-test-env-empty-lines.env"))
    (unwind-protect
         (progn
           (clear-env-vars)
           (create-test-env-file test-file "KEY1=value1

KEY2=value2")
           (is-true (load-env test-file))
           (is (string= "value1" (gethash "KEY1" *env-vars*)))
           (is (string= "value2" (gethash "KEY2" *env-vars*))))
      (delete-test-env-file test-file)
      (clear-env-vars))))

(test load-env-mixed-content
  "エッジケース: コメント、空行、正常行が混在"
  (let ((test-file "/tmp/lisp-blog-test-env-mixed.env"))
    (unwind-protect
         (progn
           (clear-env-vars)
           (create-test-env-file test-file "# Configuration file
KEY1=value1

# Another comment
KEY2=value2
")
           (is-true (load-env test-file))
           (is (= 2 (hash-table-count *env-vars*)))
           (is (string= "value1" (gethash "KEY1" *env-vars*)))
           (is (string= "value2" (gethash "KEY2" *env-vars*))))
      (delete-test-env-file test-file)
      (clear-env-vars))))

;;; D. get-env関数のテスト

(test get-env-from-env-vars
  "正常系: 環境変数ハッシュテーブルから取得"
  (clear-env-vars)
  (setf (gethash "TEST_VAR" *env-vars*) "test_value")
  (is (string= "test_value" (get-env "TEST_VAR")))
  (clear-env-vars))

(test get-env-with-default
  "正常系: デフォルト値を使用"
  (clear-env-vars)
  (is (string= "default" (get-env "NON_EXISTENT" "default")))
  (clear-env-vars))

(test get-env-not-found-no-default
  "異常系: 環境変数が存在せず、デフォルトなし"
  (clear-env-vars)
  ;; OS環境変数も存在しない前提
  (let ((result (get-env "DEFINITELY_NON_EXISTENT_VAR_12345")))
    (is (null result)))
  (clear-env-vars))

(test get-env-priority-env-file-over-os
  "優先順位: .envファイルの値がOS環境変数より優先される"
  (clear-env-vars)
  ;; .envファイルの値を設定
  (setf (gethash "TEST_PRIORITY" *env-vars*) "env_file_value")
  ;; .envファイルの値が優先される（OS環境変数があっても）
  (is (string= "env_file_value" (get-env "TEST_PRIORITY")))
  (clear-env-vars))

(test get-env-fallback-to-os
  "優先順位: .envファイルにない場合はOS環境変数にフォールバック"
  (clear-env-vars)
  ;; PATH環境変数は必ず存在するので、これをテストに使用
  (let ((path-value (uiop:getenv "PATH")))
    (is (not (null path-value)))
    (is (string= path-value (get-env "PATH"))))
  (clear-env-vars))

;;; E. Google OAuth環境変数取得のテスト

(test get-google-client-id-normal
  "正常系: GOOGLE_CLIENT_ID取得"
  (clear-env-vars)
  (setf (gethash "GOOGLE_CLIENT_ID" *env-vars*) "test-client-id-123")
  (is (string= "test-client-id-123" (get-google-client-id)))
  (clear-env-vars))

(test get-google-client-id-not-found
  "異常系: GOOGLE_CLIENT_IDが設定されていない"
  (clear-env-vars)
  ;; OS環境変数にGOOGLE_CLIENT_IDが存在しない前提でテスト
  ;; （通常のテスト環境では設定されていない）
  (unless (uiop:getenv "GOOGLE_CLIENT_ID")
    (signals error
      (get-google-client-id)))
  (clear-env-vars))

(test get-google-client-secret-normal
  "正常系: GOOGLE_CLIENT_SECRET取得"
  (clear-env-vars)
  (setf (gethash "GOOGLE_CLIENT_SECRET" *env-vars*) "test-secret-456")
  (is (string= "test-secret-456" (get-google-client-secret)))
  (clear-env-vars))

(test get-google-client-secret-not-found
  "異常系: GOOGLE_CLIENT_SECRETが設定されていない"
  (clear-env-vars)
  ;; OS環境変数にGOOGLE_CLIENT_SECRETが存在しない前提でテスト
  (unless (uiop:getenv "GOOGLE_CLIENT_SECRET")
    (signals error
      (get-google-client-secret)))
  (clear-env-vars))

(test get-google-redirect-uri-normal
  "正常系: GOOGLE_REDIRECT_URI取得"
  (clear-env-vars)
  (setf (gethash "GOOGLE_REDIRECT_URI" *env-vars*) "https://example.com/callback")
  (is (string= "https://example.com/callback" (get-google-redirect-uri)))
  (clear-env-vars))

(test get-google-redirect-uri-default
  "正常系: GOOGLE_REDIRECT_URIが未設定の場合はデフォルト値"
  (clear-env-vars)
  ;; OS環境変数にGOOGLE_REDIRECT_URIが存在しない前提でテスト
  (unless (uiop:getenv "GOOGLE_REDIRECT_URI")
    (is (string= "http://localhost:8080/api/auth/google/callback" (get-google-redirect-uri))))
  (clear-env-vars))

;;; 統合テスト

(test integration-load-and-get
  "統合: .envファイル読み込みから値取得まで"
  (let ((test-file "/tmp/lisp-blog-test-env-integration.env"))
    (unwind-protect
         (progn
           (clear-env-vars)
           (create-test-env-file test-file "GOOGLE_CLIENT_ID=integration-client-id
GOOGLE_CLIENT_SECRET=integration-secret
GOOGLE_REDIRECT_URI=http://localhost:3000/callback")
           (is-true (load-env test-file))
           (is (string= "integration-client-id" (get-google-client-id)))
           (is (string= "integration-secret" (get-google-client-secret)))
           (is (string= "http://localhost:3000/callback" (get-google-redirect-uri))))
      (delete-test-env-file test-file)
      (clear-env-vars))))
