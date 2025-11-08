(in-package :lisp-blog-test)

;;; 環境変数管理ユーティリティのテストスイート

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

(deftest env-util-tests
  ;;; A. trim-string関数のテスト

  (testing "trim-string-with-spaces - 前後の空白を削除"
    (ok (string= "hello" (trim-string "  hello  "))))

  (testing "trim-string-with-tabs - 前後のタブを削除"
    (ok (string= "world" (trim-string "	world	"))))

  (testing "trim-string-with-newlines - 前後の改行を削除"
    (ok (string= "test" (trim-string "
test
"))))

  (testing "trim-string-empty - 空文字列はそのまま"
    (ok (string= "" (trim-string ""))))

  ;;; B. parse-env-line関数のテスト

  (testing "parse-env-line-normal - 正常系: KEY=VALUE形式"
    (let ((result (parse-env-line "FOO=bar")))
      (ok (consp result))
      (ok (string= "FOO" (car result)))
      (ok (string= "bar" (cdr result)))))

  (testing "parse-env-line-with-equals-in-value - 値に=を含む場合"
    (let ((result (parse-env-line "URL=https://example.com?foo=bar")))
      (ok (string= "URL" (car result)))
      (ok (string= "https://example.com?foo=bar" (cdr result)))))

  (testing "parse-env-line-with-spaces - 前後に空白がある場合"
    (let ((result (parse-env-line "  KEY = value  ")))
      (ok (string= "KEY" (car result)))
      (ok (string= "value" (cdr result)))))

  (testing "parse-env-line-empty-value - 値が空の場合"
    (let ((result (parse-env-line "EMPTY=")))
      ;; 値が空の場合はNILを返す（実装の仕様）
      (ok (null result))))

  (testing "parse-env-line-comment - コメント行はNILを返す"
    (ok (null (parse-env-line "# This is a comment"))))

  (testing "parse-env-line-empty-line - 空行はNILを返す"
    (ok (null (parse-env-line ""))))

  (testing "parse-env-line-no-equals - =を含まない行はNILを返す"
    (ok (null (parse-env-line "INVALID LINE"))))

  (testing "parse-env-line-unicode - Unicode文字を含む値"
    (let ((result (parse-env-line "NAME=こんにちは")))
      (ok (string= "NAME" (car result)))
      (ok (string= "こんにちは" (cdr result)))))

  ;;; C. load-env関数のテスト

  (testing "load-env-normal-file - 正常系: .envファイルが存在する場合"
    (let ((test-file "/tmp/lisp-blog-test-env-normal.env"))
      (unwind-protect
           (progn
             (clear-env-vars)
             (create-test-env-file test-file "KEY1=value1
KEY2=value2")
             (ok (load-env test-file))
             (ok (string= "value1" (gethash "KEY1" *env-vars*)))
             (ok (string= "value2" (gethash "KEY2" *env-vars*))))
        (delete-test-env-file test-file)
        (clear-env-vars))))

  (testing "load-env-file-not-found - 異常系: ファイルが存在しない"
    (clear-env-vars)
    (let ((result (load-env "/tmp/non-existent-file.env")))
      ;; ファイルが存在しない場合はNILを返す
      (ok (null result)))
    (clear-env-vars))

  (testing "load-env-empty-file - エッジケース: 空ファイル"
    (let ((test-file "/tmp/lisp-blog-test-env-empty.env"))
      (unwind-protect
           (progn
             (clear-env-vars)
             (create-test-env-file test-file "")
             (ok (load-env test-file))
             (ok (zerop (hash-table-count *env-vars*))))
        (delete-test-env-file test-file)
        (clear-env-vars))))

  (testing "load-env-comment-only - エッジケース: コメント行のみ"
    (let ((test-file "/tmp/lisp-blog-test-env-comment.env"))
      (unwind-protect
           (progn
             (clear-env-vars)
             (create-test-env-file test-file "# Comment only
# Another comment")
             (ok (load-env test-file))
             (ok (zerop (hash-table-count *env-vars*))))
        (delete-test-env-file test-file)
        (clear-env-vars))))

  (testing "load-env-with-empty-lines - エッジケース: 空行を含む"
    (let ((test-file "/tmp/lisp-blog-test-env-empty-lines.env"))
      (unwind-protect
           (progn
             (clear-env-vars)
             (create-test-env-file test-file "KEY1=value1

KEY2=value2")
             (ok (load-env test-file))
             (ok (string= "value1" (gethash "KEY1" *env-vars*)))
             (ok (string= "value2" (gethash "KEY2" *env-vars*))))
        (delete-test-env-file test-file)
        (clear-env-vars))))

  (testing "load-env-mixed-content - エッジケース: コメント、空行、正常行が混在"
    (let ((test-file "/tmp/lisp-blog-test-env-mixed.env"))
      (unwind-protect
           (progn
             (clear-env-vars)
             (create-test-env-file test-file "# Configuration file
KEY1=value1

# Another comment
KEY2=value2
")
             (ok (load-env test-file))
             (ok (= 2 (hash-table-count *env-vars*)))
             (ok (string= "value1" (gethash "KEY1" *env-vars*)))
             (ok (string= "value2" (gethash "KEY2" *env-vars*))))
        (delete-test-env-file test-file)
        (clear-env-vars))))

  ;;; D. get-env関数のテスト

  (testing "get-env-from-env-vars - 正常系: 環境変数ハッシュテーブルから取得"
    (clear-env-vars)
    (setf (gethash "TEST_VAR" *env-vars*) "test_value")
    (ok (string= "test_value" (get-env "TEST_VAR")))
    (clear-env-vars))

  (testing "get-env-with-default - 正常系: デフォルト値を使用"
    (clear-env-vars)
    (ok (string= "default" (get-env "NON_EXISTENT" "default")))
    (clear-env-vars))

  (testing "get-env-not-found-no-default - 異常系: 環境変数が存在せず、デフォルトなし"
    (clear-env-vars)
    ;; OS環境変数も存在しない前提
    (let ((result (get-env "DEFINITELY_NON_EXISTENT_VAR_12345")))
      (ok (null result)))
    (clear-env-vars))

  (testing "get-env-priority-env-file-over-os - 優先順位: .envファイルの値がOS環境変数より優先される"
    (clear-env-vars)
    ;; .envファイルの値を設定
    (setf (gethash "TEST_PRIORITY" *env-vars*) "env_file_value")
    ;; .envファイルの値が優先される（OS環境変数があっても）
    (ok (string= "env_file_value" (get-env "TEST_PRIORITY")))
    (clear-env-vars))

  (testing "get-env-fallback-to-os - 優先順位: .envファイルにない場合はOS環境変数にフォールバック"
    (clear-env-vars)
    ;; PATH環境変数は必ず存在するので、これをテストに使用
    (let ((path-value (uiop:getenv "PATH")))
      (ok (not (null path-value)))
      (ok (string= path-value (get-env "PATH"))))
    (clear-env-vars))

  ;;; E. Google OAuth環境変数取得のテスト

  (testing "get-google-client-id-normal - 正常系: GOOGLE_CLIENT_ID取得"
    (clear-env-vars)
    (setf (gethash "GOOGLE_CLIENT_ID" *env-vars*) "test-client-id-123")
    (ok (string= "test-client-id-123" (get-google-client-id)))
    (clear-env-vars))

  (testing "get-google-client-id-not-found - 異常系: GOOGLE_CLIENT_IDが設定されていない"
    (clear-env-vars)
    ;; OS環境変数にGOOGLE_CLIENT_IDが存在しない前提でテスト
    ;; （通常のテスト環境では設定されていない）
    (unless (uiop:getenv "GOOGLE_CLIENT_ID")
      (ok (handler-case
              (progn
                (get-google-client-id)
                nil)  ; エラーが発生しなければnil
            (error () t))))  ; エラーが発生すればt
    (clear-env-vars))

  (testing "get-google-client-secret-normal - 正常系: GOOGLE_CLIENT_SECRET取得"
    (clear-env-vars)
    (setf (gethash "GOOGLE_CLIENT_SECRET" *env-vars*) "test-secret-456")
    (ok (string= "test-secret-456" (get-google-client-secret)))
    (clear-env-vars))

  (testing "get-google-client-secret-not-found - 異常系: GOOGLE_CLIENT_SECRETが設定されていない"
    (clear-env-vars)
    ;; OS環境変数にGOOGLE_CLIENT_SECRETが存在しない前提でテスト
    (unless (uiop:getenv "GOOGLE_CLIENT_SECRET")
      (ok (handler-case
              (progn
                (get-google-client-secret)
                nil)  ; エラーが発生しなければnil
            (error () t))))  ; エラーが発生すればt
    (clear-env-vars))

  (testing "get-google-redirect-uri-normal - 正常系: GOOGLE_REDIRECT_URI取得"
    (clear-env-vars)
    (setf (gethash "GOOGLE_REDIRECT_URI" *env-vars*) "https://example.com/callback")
    (ok (string= "https://example.com/callback" (get-google-redirect-uri)))
    (clear-env-vars))

  (testing "get-google-redirect-uri-default - 正常系: GOOGLE_REDIRECT_URIが未設定の場合はデフォルト値"
    (clear-env-vars)
    ;; OS環境変数にGOOGLE_REDIRECT_URIが存在しない前提でテスト
    (unless (uiop:getenv "GOOGLE_REDIRECT_URI")
      (ok (string= "http://localhost:8080/api/auth/google/callback" (get-google-redirect-uri))))
    (clear-env-vars))

  ;;; 統合テスト

  (testing "integration-load-and-get - 統合: .envファイル読み込みから値取得まで"
    (let ((test-file "/tmp/lisp-blog-test-env-integration.env"))
      (unwind-protect
           (progn
             (clear-env-vars)
             (create-test-env-file test-file "GOOGLE_CLIENT_ID=integration-client-id
GOOGLE_CLIENT_SECRET=integration-secret
GOOGLE_REDIRECT_URI=http://localhost:3000/callback")
             (ok (load-env test-file))
             (ok (string= "integration-client-id" (get-google-client-id)))
             (ok (string= "integration-secret" (get-google-client-secret)))
             (ok (string= "http://localhost:3000/callback" (get-google-redirect-uri))))
        (delete-test-env-file test-file)
        (clear-env-vars)))))
