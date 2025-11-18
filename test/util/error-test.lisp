(in-package :lisp-blog-test)

;;; エラーレスポンス生成関数のテストスイート

(deftest error-tests

;;; generate-error-id のテスト
  (testing "generate-error-id-format - エラーIDの形式テスト"
  (let ((error-id (lisp-blog.util.error:generate-error-id)))
    ;; "err_" で始まること
    (ok (search "err_" error-id))
    ;; 長さが12文字（"err_" + 8文字）
    (ok (= 12 (length error-id)))
    ;; 小文字英数字のみ（"err_"以降の8文字）
    (let ((suffix (subseq error-id 4)))
      (ok (every (lambda (c)
                   (or (digit-char-p c)
                       (char<= #\a c #\z)))
                 suffix)))))

  (testing "generate-error-id-uniqueness - エラーIDの一意性（高確率で異なるIDが生成される）"
  (let ((ids (loop repeat 100
                   collect (lisp-blog.util.error:generate-error-id))))
    ;; 100個生成して全て異なることを確認（確率的にはほぼ確実）
    (ok (= 100 (length (remove-duplicates ids :test #'string=))))))


;;; make-error-response のテスト

  (testing "make-error-response-basic - 基本的なエラーレスポンス生成"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response :test-error "Test error message")
    ;; デフォルトステータスは400
    (ok (= 400 status))
    ;; Content-Typeヘッダー
    (ok (string= "application/json" (getf headers :content-type)))
    ;; JSONパース
    (let ((parsed (jonathan:parse json :as :plist)))
      (ok (not (getf parsed :|success|)))
      (let ((error-obj (getf parsed :|error|)))
        (ok (string= "TEST-ERROR" (getf error-obj :|code|)))
        (ok (string= "Test error message" (getf error-obj :|message|)))
        ;; error_idが含まれていること
        (ok (getf error-obj :|error_id|))
        (ok (search "err_" (getf error-obj :|error_id|)))))))

  (testing "make-error-response-with-custom-status - カスタムステータスコード付きエラーレスポンス"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response :not-found "Resource not found" :status 404)
    (ok (= 404 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "NOT-FOUND" (getf error-obj :|code|)))
      (ok (string= "Resource not found" (getf error-obj :|message|))))))

  (testing "make-error-response-with-field - フィールド指定付きエラーレスポンス"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response
       :validation-error
       "Username is required"
       :field "username")
    (ok (= 400 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "VALIDATION-ERROR" (getf error-obj :|code|)))
      (ok (string= "Username is required" (getf error-obj :|message|)))
      (ok (string= "username" (getf error-obj :|field|))))))

  (testing "make-error-response-with-details - 詳細情報付きエラーレスポンス"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response
       :validation-error
       "Password too short"
       :details (list :|min_length| 8 :|actual_length| 5))
    (ok (= 400 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|))
           (details (getf error-obj :|details|)))
      (ok (= 8 (getf details :|min_length|)))
      (ok (= 5 (getf details :|actual_length|))))))

  (testing "make-error-response-with-custom-error-id - カスタムエラーID付きエラーレスポンス"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response
       :test-error
       "Test message"
       :error-id "err_custom123")
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "err_custom123" (getf error-obj :|error_id|))))))

  (testing "make-error-response-code-formats - エラーコードの各種形式テスト"
  ;; キーワード形式
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response :test-error "Test")
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "TEST-ERROR" (getf error-obj :|code|)))))

  ;; 文字列形式
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response "custom-error" "Test")
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "CUSTOM-ERROR" (getf error-obj :|code|))))))


;;; validation-error-response のテスト

  (testing "validation-error-response-basic - バリデーションエラーレスポンス"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:validation-error-response "Invalid input")
    (ok (= 400 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "VALIDATION-ERROR" (getf error-obj :|code|)))
      (ok (string= "Invalid input" (getf error-obj :|message|))))))

  (testing "validation-error-response-with-field - フィールド指定付きバリデーションエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:validation-error-response
       "Username is required"
       :field "username")
    (ok (= 400 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "username" (getf error-obj :|field|))))))

  (testing "validation-error-response-with-details - 詳細情報付きバリデーションエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:validation-error-response
       "Invalid format"
       :field "email"
       :details (list :|pattern| "^[a-z]+@[a-z]+\\.[a-z]+$"))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|))
           (details (getf error-obj :|details|)))
      (ok (string= "email" (getf error-obj :|field|)))
      (ok (stringp (getf details :|pattern|))))))


;;; auth-error-response のテスト

  (testing "auth-error-response-required - 認証が必要エラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:auth-error-response :required)
    (ok (= 401 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "AUTH-REQUIRED" (getf error-obj :|code|)))
      (ok (string= "Authentication required" (getf error-obj :|message|))))))

  (testing "auth-error-response-invalid-credentials - 認証情報不正エラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:auth-error-response :invalid-credentials)
    (ok (= 401 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "AUTH-INVALID-CREDENTIALS" (getf error-obj :|code|)))
      (ok (string= "Invalid credentials" (getf error-obj :|message|))))))

  (testing "auth-error-response-session-expired - セッション期限切れエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:auth-error-response :session-expired)
    (ok (= 401 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "AUTH-SESSION-EXPIRED" (getf error-obj :|code|))))))

  (testing "auth-error-response-permission-denied - 権限不足エラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:auth-error-response :permission-denied)
    (ok (= 403 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "AUTH-PERMISSION-DENIED" (getf error-obj :|code|))))))

  (testing "auth-error-response-with-custom-message - カスタムメッセージ付き認証エラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:auth-error-response :required :message "Please login to continue")
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "Please login to continue" (getf error-obj :|message|))))))

  (testing "auth-error-response-unknown-type - 不明な認証エラータイプ"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:auth-error-response :unknown-type)
    (ok (= 401 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "AUTH-ERROR" (getf error-obj :|code|))))))


;;; resource-error-response のテスト

  (testing "resource-error-response-not-found - リソース未検出エラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:resource-error-response :not-found
                                                   :resource-type "post")
    (ok (= 404 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "RESOURCE-NOT-FOUND" (getf error-obj :|code|)))
      (ok (string= "post not found" (getf error-obj :|message|))))))

  (testing "resource-error-response-not-found-with-id - ID付きリソース未検出エラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:resource-error-response :not-found
                                                   :resource-type "user"
                                                   :resource-id 123)
    (ok (= 404 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|))
           (details (getf error-obj :|details|)))
      (ok (string= "user" (getf details :|resource_type|)))
      (ok (= 123 (getf details :|resource_id|))))))

  (testing "resource-error-response-already-exists - リソース既存エラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:resource-error-response :already-exists
                                                   :resource-type "user")
    (ok (= 409 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "RESOURCE-ALREADY-EXISTS" (getf error-obj :|code|)))
      (ok (string= "user already exists" (getf error-obj :|message|))))))

  (testing "resource-error-response-conflict - リソース競合エラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:resource-error-response :conflict
                                                   :resource-type "post")
    (ok (= 409 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "RESOURCE-CONFLICT" (getf error-obj :|code|))))))

  (testing "resource-error-response-with-custom-message - カスタムメッセージ付きリソースエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:resource-error-response :not-found
                                                   :message "The requested item was not found"
                                                   :resource-type "item")
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "The requested item was not found" (getf error-obj :|message|))))))


;;; business-error-response のテスト

  (testing "business-error-response-basic - ビジネスロジックエラーレスポンス"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:business-error-response :already-published
                                                   "Post is already published")
    (ok (= 400 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "ALREADY-PUBLISHED" (getf error-obj :|code|)))
      (ok (string= "Post is already published" (getf error-obj :|message|))))))

  (testing "business-error-response-with-details - 詳細情報付きビジネスロジックエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:business-error-response
       :invalid-state
       "Cannot transition from draft to archived"
       :details (list :|current_state| "draft"
                     :|requested_state| "archived"
                     :|allowed_states| (list "published" "deleted")))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|))
           (details (getf error-obj :|details|)))
      (ok (string= "draft" (getf details :|current_state|)))
      (ok (string= "archived" (getf details :|requested_state|)))
      (ok (listp (getf details :|allowed_states|))))))


;;; system-error-response のテスト

  (testing "system-error-response-database - データベースエラーレスポンス"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:system-error-response :database)
    (ok (= 500 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "SYSTEM-DATABASE-ERROR" (getf error-obj :|code|)))
      (ok (string= "Database error occurred" (getf error-obj :|message|))))))

  (testing "system-error-response-timeout - タイムアウトエラーレスポンス"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:system-error-response :timeout)
    (ok (= 504 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "SYSTEM-TIMEOUT" (getf error-obj :|code|))))))

  (testing "system-error-response-unavailable - サービス利用不可エラーレスポンス"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:system-error-response :unavailable)
    (ok (= 503 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "SYSTEM-SERVICE-UNAVAILABLE" (getf error-obj :|code|))))))

  (testing "system-error-response-internal - 内部エラーレスポンス（デフォルト）"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:system-error-response :unknown-type)
    (ok (= 500 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "SYSTEM-INTERNAL-ERROR" (getf error-obj :|code|))))))

  (testing "system-error-response-with-custom-message - カスタムメッセージ付きシステムエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:system-error-response :database :message "Connection pool exhausted")
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "Connection pool exhausted" (getf error-obj :|message|))))))


;;; condition-to-response のテスト

  (testing "condition-to-response-validation-error - バリデーションエラー条件からレスポンスへの変換"
  (let ((condition (make-condition 'lisp-blog.util.conditions:validation-error
                                   :message "Username is required"
                                   :field "username")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition)
      (ok (= 400 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "VALIDATION-ERROR" (getf error-obj :|code|)))
        (ok (string= "Username is required" (getf error-obj :|message|)))
        (ok (string= "username" (getf error-obj :|field|)))))))

  (testing "condition-to-response-authentication-error - 認証エラー条件からレスポンスへの変換"
  (let ((condition (make-condition 'lisp-blog.util.conditions:authentication-error
                                   :code :auth-required
                                   :message "Authentication required")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition)
      (ok (= 401 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "AUTH-REQUIRED" (getf error-obj :|code|)))))))

  (testing "condition-to-response-authorization-error - 認可エラー条件からレスポンスへの変換"
  (let ((condition (make-condition 'lisp-blog.util.conditions:authorization-error
                                   :message "Permission denied")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition)
      (ok (= 403 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "AUTH-PERMISSION-DENIED" (getf error-obj :|code|)))))))

  (testing "condition-to-response-resource-not-found-error - リソース未検出エラー条件からレスポンスへの変換"
  (let ((condition (make-condition 'lisp-blog.util.conditions:resource-not-found-error
                                   :message "Post not found"
                                   :resource-type "post"
                                   :resource-id 999)))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition)
      (ok (= 404 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|))
             (details (getf error-obj :|details|)))
        (ok (string= "RESOURCE-NOT-FOUND" (getf error-obj :|code|)))
        (ok (string= "post" (getf details :|resource_type|)))
        (ok (= 999 (getf details :|resource_id|)))))))

  (testing "condition-to-response-resource-conflict-error - リソース競合エラー条件からレスポンスへの変換"
  (let ((condition (make-condition 'lisp-blog.util.conditions:resource-conflict-error
                                   :message "Username already exists"
                                   :resource-type "user")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition)
      (ok (= 409 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "RESOURCE-CONFLICT" (getf error-obj :|code|)))))))

  (testing "condition-to-response-business-logic-error - ビジネスロジックエラー条件からレスポンスへの変換"
  (let ((condition (make-condition 'lisp-blog.util.conditions:business-logic-error
                                   :code :already-published
                                   :message "Post is already published"
                                   :details (list :|post_id| 42))))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition)
      (ok (= 400 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|))
             (details (getf error-obj :|details|)))
        (ok (string= "ALREADY-PUBLISHED" (getf error-obj :|code|)))
        (ok (= 42 (getf details :|post_id|)))))))

  (testing "condition-to-response-system-error - システムエラー条件からレスポンスへの変換"
  (let ((condition (make-condition 'lisp-blog.util.conditions:system-error
                                   :message "Database connection failed")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition)
      (ok (= 500 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "SYSTEM-INTERNAL-ERROR" (getf error-obj :|code|)))))))

  (testing "condition-to-response-generic-lisp-blog-error - 汎用lisp-blog-errorからレスポンスへの変換"
  (let ((condition (make-condition 'lisp-blog.util.conditions:lisp-blog-error
                                   :code :custom-error
                                   :message "Custom error message"
                                   :details (list :|info| "test"))))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition)
      (ok (= 500 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "CUSTOM-ERROR" (getf error-obj :|code|)))
        (ok (string= "Custom error message" (getf error-obj :|message|)))))))


;;; エッジケーステスト

  (testing "error-response-with-empty-message - 空のエラーメッセージ"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response :test-error "")
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "" (getf error-obj :|message|))))))

  (testing "error-response-with-special-characters - 特殊文字を含むエラーメッセージ"
  (let ((message "Error: \"quoted\" and <tags> & ampersand"))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:make-error-response :test-error message)
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        ;; JSONエスケープが正しく行われていること
        (ok (string= message (getf error-obj :|message|)))))))

  (testing "error-response-with-unicode - Unicode文字を含むエラーメッセージ"
  (let ((message "エラー: 無効な入力です 😀"))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:make-error-response :test-error message)
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= message (getf error-obj :|message|)))))))

  (testing "error-response-with-nil-details - nilの詳細情報"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response :test-error "Test" :details nil)
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      ;; detailsフィールドが含まれていないこと
      (ok (not (member :|details| error-obj))))))

  (testing "error-response-with-empty-details - 空の詳細情報plist"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:make-error-response :test-error "Test" :details (list))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|))
           (details (getf error-obj :|details|)))
      ;; 空のリストはdetailsに含まれる
      (ok (listp details))
      ;; 空のリストであること
      (ok (null details)))))


;;; カスタムerror_idのテスト（フェーズ2: error_id統一対応）

  (testing "validation-error-response-with-custom-error-id - カスタムerror_id付きバリデーションエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:validation-error-response
       "Invalid input"
       :field "username"
       :error-id "err_custom001")
    (ok (= 400 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "err_custom001" (getf error-obj :|error_id|)))
      (ok (string= "VALIDATION-ERROR" (getf error-obj :|code|)))
      (ok (string= "Invalid input" (getf error-obj :|message|))))))

  (testing "auth-error-response-with-custom-error-id - カスタムerror_id付き認証エラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:auth-error-response
       :required
       :message "Please login"
       :error-id "err_custom002")
    (ok (= 401 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "err_custom002" (getf error-obj :|error_id|)))
      (ok (string= "AUTH-REQUIRED" (getf error-obj :|code|))))))

  (testing "resource-error-response-with-custom-error-id - カスタムerror_id付きリソースエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:resource-error-response
       :not-found
       :resource-type "post"
       :resource-id 123
       :error-id "err_custom003")
    (ok (= 404 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "err_custom003" (getf error-obj :|error_id|)))
      (ok (string= "RESOURCE-NOT-FOUND" (getf error-obj :|code|))))))

  (testing "business-error-response-with-custom-error-id - カスタムerror_id付きビジネスエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:business-error-response
       :already-published
       "Post is already published"
       :error-id "err_custom004")
    (ok (= 400 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "err_custom004" (getf error-obj :|error_id|)))
      (ok (string= "ALREADY-PUBLISHED" (getf error-obj :|code|))))))

  (testing "system-error-response-with-custom-error-id - カスタムerror_id付きシステムエラー"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.error:system-error-response
       :database
       :message "Database connection failed"
       :error-id "err_custom005")
    (ok (= 500 status))
    (let* ((parsed (jonathan:parse json :as :plist))
           (error-obj (getf parsed :|error|)))
      (ok (string= "err_custom005" (getf error-obj :|error_id|)))
      (ok (string= "SYSTEM-DATABASE-ERROR" (getf error-obj :|code|))))))

  (testing "condition-to-response-with-custom-error-id-validation - カスタムerror_id付きCondition変換（バリデーション）"
  (let ((condition (make-condition 'lisp-blog.util.conditions:validation-error
                                   :message "Test validation error"
                                   :field "username")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition :error-id "err_test1234")
      (ok (= 400 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "VALIDATION-ERROR" (getf error-obj :|code|)))
        (ok (string= "Test validation error" (getf error-obj :|message|)))
        (ok (string= "err_test1234" (getf error-obj :|error_id|)))))))

  (testing "condition-to-response-with-custom-error-id-authentication - カスタムerror_id付きCondition変換（認証）"
  (let ((condition (make-condition 'lisp-blog.util.conditions:authentication-error
                                   :code :auth-required
                                   :message "Authentication required")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition :error-id "err_test2345")
      (ok (= 401 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "AUTH-REQUIRED" (getf error-obj :|code|)))
        (ok (string= "err_test2345" (getf error-obj :|error_id|)))))))

  (testing "condition-to-response-with-custom-error-id-authorization - カスタムerror_id付きCondition変換（認可）"
  (let ((condition (make-condition 'lisp-blog.util.conditions:authorization-error
                                   :message "Permission denied")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition :error-id "err_test3456")
      (ok (= 403 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "AUTH-PERMISSION-DENIED" (getf error-obj :|code|)))
        (ok (string= "err_test3456" (getf error-obj :|error_id|)))))))

  (testing "condition-to-response-with-custom-error-id-resource-not-found - カスタムerror_id付きCondition変換（リソース未検出）"
  (let ((condition (make-condition 'lisp-blog.util.conditions:resource-not-found-error
                                   :message "Post not found"
                                   :resource-type "post"
                                   :resource-id 999)))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition :error-id "err_test4567")
      (ok (= 404 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "RESOURCE-NOT-FOUND" (getf error-obj :|code|)))
        (ok (string= "err_test4567" (getf error-obj :|error_id|)))))))

  (testing "condition-to-response-with-custom-error-id-resource-conflict - カスタムerror_id付きCondition変換（リソース競合）"
  (let ((condition (make-condition 'lisp-blog.util.conditions:resource-conflict-error
                                   :message "Username already exists"
                                   :resource-type "user")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition :error-id "err_test5678")
      (ok (= 409 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "RESOURCE-CONFLICT" (getf error-obj :|code|)))
        (ok (string= "err_test5678" (getf error-obj :|error_id|)))))))

  (testing "condition-to-response-with-custom-error-id-business-logic - カスタムerror_id付きCondition変換（ビジネスロジック）"
  (let ((condition (make-condition 'lisp-blog.util.conditions:business-logic-error
                                   :code :already-published
                                   :message "Post is already published"
                                   :details (list :|post_id| 42))))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition :error-id "err_test6789")
      (ok (= 400 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "ALREADY-PUBLISHED" (getf error-obj :|code|)))
        (ok (string= "err_test6789" (getf error-obj :|error_id|)))))))

  (testing "condition-to-response-with-custom-error-id-system - カスタムerror_id付きCondition変換（システムエラー）"
  (let ((condition (make-condition 'lisp-blog.util.conditions:system-error
                                   :message "Database connection failed")))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition :error-id "err_test7890")
      (ok (= 500 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "SYSTEM-INTERNAL-ERROR" (getf error-obj :|code|)))
        (ok (string= "err_test7890" (getf error-obj :|error_id|)))))))

  (testing "condition-to-response-with-custom-error-id-generic - カスタムerror_id付きCondition変換（汎用エラー）"
  (let ((condition (make-condition 'lisp-blog.util.conditions:lisp-blog-error
                                   :code :custom-error
                                   :message "Custom error message"
                                   :details (list :|info| "test"))))
    (multiple-value-bind (json status headers)
        (lisp-blog.util.error:condition-to-response condition :error-id "err_test8901")
      (ok (= 500 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (error-obj (getf parsed :|error|)))
        (ok (string= "CUSTOM-ERROR" (getf error-obj :|code|)))
        (ok (string= "err_test8901" (getf error-obj :|error_id|)))))))
)
