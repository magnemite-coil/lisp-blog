(in-package :lisp-blog-test)

;;; JSON処理のテストスイート

(deftest json-tests
  (testing "json-success-response - 成功レスポンスのJSON生成"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-success (list :|id| 1 :|username| "test"))
      (ok (= 200 status))
      (ok (string= "application/json; charset=utf-8"
                   (getf headers :content-type)))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (getf parsed :|success|))
        (ok (= 1 (getf (getf parsed :|data|) :|id|)))
        (ok (string= "test" (getf (getf parsed :|data|) :|username|))))))

  (testing "json-success-with-message - メッセージ付き成功レスポンス"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-success nil :message "Operation successful")
      (ok (= 200 status))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (getf parsed :|success|))
        (ok (string= "Operation successful" (getf parsed :|message|))))))

  (testing "json-success-with-custom-status - カスタムステータスコード付き成功レスポンス"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-success (list :|id| 1) :status 201)
      (ok (= 201 status))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (getf parsed :|success|))
        (ok (= 1 (getf (getf parsed :|data|) :|id|))))))

  (testing "json-success-with-nil-data - nilデータの成功レスポンス"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-success nil)
      (ok (= 200 status))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (getf parsed :|success|))
        ;; nilはJSONのnullになる
        (ok (null (getf parsed :|data|))))))

  (testing "json-success-with-empty-list - 空リストの成功レスポンス"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-success (list))
      (ok (= 200 status))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (getf parsed :|success|)))))

  (testing "json-success-with-array-data - 配列データの成功レスポンス"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-success
          (list (list :|id| 1 :|name| "item1")
                (list :|id| 2 :|name| "item2")))
      (ok (= 200 status))
      (let* ((parsed (jonathan:parse json :as :plist))
             (data (getf parsed :|data|)))
        (ok (getf parsed :|success|))
        (ok (= 2 (length data)))
        (ok (= 1 (getf (first data) :|id|)))
        (ok (string= "item1" (getf (first data) :|name|))))))

  (testing "json-error-response - エラーレスポンスのJSON生成"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error "Invalid input" :status 400)
      (ok (= 400 status))
      (ok (string= "application/json; charset=utf-8"
                   (getf headers :content-type)))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (not (getf parsed :|success|)))
        (ok (string= "Invalid input" (getf parsed :|error|))))))

  (testing "json-error-default-status - エラーレスポンスのデフォルトステータス"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error "Error message")
      ;; デフォルトは400
      (ok (= 400 status))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (not (getf parsed :|success|)))
        (ok (string= "Error message" (getf parsed :|error|))))))

  (testing "json-error-various-status-codes - 各種ステータスコードのエラーレスポンス"
    ;; 401 Unauthorized
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error "Not authenticated" :status 401)
      (ok (= 401 status)))

    ;; 403 Forbidden
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error "Permission denied" :status 403)
      (ok (= 403 status)))

    ;; 404 Not Found
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error "Not found" :status 404)
      (ok (= 404 status)))

    ;; 409 Conflict
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error "Already exists" :status 409)
      (ok (= 409 status)))

    ;; 500 Internal Server Error
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error "Server error" :status 500)
      (ok (= 500 status))))

  (testing "json-error-empty-message - 空のエラーメッセージ"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error "")
      (ok (= 400 status))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (not (getf parsed :|success|)))
        (ok (string= "" (getf parsed :|error|))))))

  (testing "json-error-long-message - 長いエラーメッセージ"
    (let ((long-message (make-string 1000 :initial-element #\a)))
      (multiple-value-bind (json status headers)
          (lisp-blog.util.json:json-error long-message)
        (ok (= 400 status))
        (let ((parsed (jonathan:parse json :as :plist)))
          (ok (not (getf parsed :|success|)))
          (ok (string= long-message (getf parsed :|error|)))))))

  (testing "json-error-special-characters - 特殊文字を含むエラーメッセージ"
    (let ((message "Error: Invalid input \"test\" with <tags>"))
      (multiple-value-bind (json status headers)
          (lisp-blog.util.json:json-error message)
        (let ((parsed (jonathan:parse json :as :plist)))
          (ok (not (getf parsed :|success|)))
          ;; JSONエスケープされているはず
          (ok (string= message (getf parsed :|error|)))))))

  (testing "json-error-unicode-message - Unicode文字を含むエラーメッセージ"
    (let ((message "エラー: 無効な入力です"))
      (multiple-value-bind (json status headers)
          (lisp-blog.util.json:json-error message)
        (let ((parsed (jonathan:parse json :as :plist)))
          (ok (not (getf parsed :|success|)))
          (ok (string= message (getf parsed :|error|)))))))

  (testing "json-response-content-type - Content-Typeヘッダーが正しく設定されている"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-success nil)
      (ok (string= "application/json; charset=utf-8"
                   (getf headers :content-type))))

    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error "Error")
      (ok (string= "application/json; charset=utf-8"
                   (getf headers :content-type)))))

  ;; ⭐ v2.0: エラーコード付きエラーレスポンスのテスト
  (testing "json-error-with-code - エラーコード付きエラーレスポンス生成"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error-with-code "TEST_ERROR" "This is a test error")
      (ok (= 400 status))
      (ok (getf headers :content-type))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (not (getf parsed :|success|)))
        (ok (getf parsed :|error|))
        (let ((error (getf parsed :|error|)))
          (ok (string= "TEST_ERROR" (getf error :|code|)))
          (ok (string= "This is a test error" (getf error :|message|)))))))

  (testing "json-error-with-code - カスタムステータスコード"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error-with-code "NOT_FOUND" "Resource not found" :status 404)
      (ok (= 404 status))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (not (getf parsed :|success|)))
        (let ((error (getf parsed :|error|)))
          (ok (string= "NOT_FOUND" (getf error :|code|)))
          (ok (string= "Resource not found" (getf error :|message|)))))))

  (testing "json-error-with-code - CORSヘッダーを含む"
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error-with-code "ERROR" "message")
      (ok (getf headers :access-control-allow-origin))
      (ok (getf headers :access-control-allow-credentials))))

  (testing "json-error-with-code - 各種エラーコードのテスト"
    ;; CSRF_TOKEN_INVALID (403)
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error-with-code "CSRF_TOKEN_INVALID" "CSRF token is invalid" :status 403)
      (ok (= 403 status))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (string= "CSRF_TOKEN_INVALID" (getf (getf parsed :|error|) :|code|)))))

    ;; PAYLOAD_TOO_LARGE (413)
    (multiple-value-bind (json status headers)
        (lisp-blog.util.json:json-error-with-code "PAYLOAD_TOO_LARGE" "Request body exceeds limit" :status 413)
      (ok (= 413 status))
      (let ((parsed (jonathan:parse json :as :plist)))
        (ok (string= "PAYLOAD_TOO_LARGE" (getf (getf parsed :|error|) :|code|)))))))
