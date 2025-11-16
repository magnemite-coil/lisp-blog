(in-package :lisp-blog-test)

;;; 入力値バリデーション関数のテストスイート

(deftest validation-tests
  (testing "safe-parse-integer-with-nil"
    (ok (null (lisp-blog.util.validation:safe-parse-integer nil :field "test"))
        "nilを渡した場合はnilを返す"))

  (testing "safe-parse-integer-with-integer"
    (ok (= 42 (lisp-blog.util.validation:safe-parse-integer 42 :field "test"))
        "既に整数の場合はそのまま返す")
    (ok (= -10 (lisp-blog.util.validation:safe-parse-integer -10 :field "test")))
    (ok (= 0 (lisp-blog.util.validation:safe-parse-integer 0 :field "test"))))

  (testing "safe-parse-integer-with-valid-string"
    (ok (= 123 (lisp-blog.util.validation:safe-parse-integer "123" :field "test"))
        "正しい数値文字列をパース")
    (ok (= -456 (lisp-blog.util.validation:safe-parse-integer "-456" :field "test")))
    (ok (= 0 (lisp-blog.util.validation:safe-parse-integer "0" :field "test"))))

  (testing "safe-parse-integer-with-invalid-string"
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer "abc" :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t))
        "不正な文字列でvalidation-errorを発生")
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer "12.34" :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t)))
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer "12 34" :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t)))
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer "" :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t))))

  (testing "safe-parse-integer-with-non-string-non-integer"
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer 12.5 :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t))
        "文字列でも整数でもない型でvalidation-errorを発生")
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer :symbol :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t)))
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer '(1 2 3) :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t))))

  (testing "safe-parse-integer-error-message-includes-field"
    (handler-case
        (lisp-blog.util.validation:safe-parse-integer "invalid" :field "post_id")
      (lisp-blog.util.conditions:validation-error (e)
        (ok (search "post_id" (format nil "~A" e))
            "エラーメッセージにフィールド名が含まれる"))
      (:no-error ()
        (ok nil "validation-errorが発生しなかった"))))

  (testing "safe-parse-integer-with-whitespace"
    (ok (= 123 (lisp-blog.util.validation:safe-parse-integer " 123 " :field "test"))
        "前後の空白を含む文字列は自動的にトリムされて正常にパースされる")
    (ok (= 456 (lisp-blog.util.validation:safe-parse-integer "  456" :field "test")))
    (ok (= 789 (lisp-blog.util.validation:safe-parse-integer "789  " :field "test"))))

  (testing "safe-parse-integer-with-special-characters"
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer "12<script>" :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t))
        "特殊文字を含む文字列でエラー")
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer "34'; DROP TABLE" :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t)))
    (ok (handler-case
            (progn (lisp-blog.util.validation:safe-parse-integer "../etc/passwd" :field "test") nil)
          (lisp-blog.util.conditions:validation-error () t))))

  (testing "safe-parse-positive-integer-with-nil"
    (ok (null (lisp-blog.util.validation:safe-parse-positive-integer nil :field "test"))
        "nilを渡した場合はnilを返す"))

  (testing "safe-parse-positive-integer-with-positive-integer"
    (ok (= 1 (lisp-blog.util.validation:safe-parse-positive-integer 1 :field "test"))
        "正の整数の場合はそのまま返す")
    (ok (= 42 (lisp-blog.util.validation:safe-parse-positive-integer 42 :field "test")))
    (ok (= 9999 (lisp-blog.util.validation:safe-parse-positive-integer 9999 :field "test"))))

  (testing "safe-parse-positive-integer-with-zero"
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer 0 :field "test")
              nil)
          (lisp-blog.util.conditions:validation-error () t))
        "0でvalidation-errorを発生"))

  (testing "safe-parse-positive-integer-with-negative"
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer -1 :field "test")
              nil)
          (lisp-blog.util.conditions:validation-error () t))
        "負の数でvalidation-errorを発生")
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer -100 :field "test")
              nil)
          (lisp-blog.util.conditions:validation-error () t))))

  (testing "safe-parse-positive-integer-with-valid-string"
    (ok (= 123 (lisp-blog.util.validation:safe-parse-positive-integer "123" :field "test"))
        "正の数値文字列をパース")
    (ok (= 1 (lisp-blog.util.validation:safe-parse-positive-integer "1" :field "test"))))

  (testing "safe-parse-positive-integer-with-zero-string"
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer "0" :field "test")
              nil)
          (lisp-blog.util.conditions:validation-error () t))
        "文字列'0'でvalidation-errorを発生"))

  (testing "safe-parse-positive-integer-with-negative-string"
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer "-1" :field "test")
              nil)
          (lisp-blog.util.conditions:validation-error () t))
        "負の数値文字列でvalidation-errorを発生")
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer "-999" :field "test")
              nil)
          (lisp-blog.util.conditions:validation-error () t))))

  (testing "safe-parse-positive-integer-with-invalid-string"
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer "abc" :field "test")
              nil)
          (lisp-blog.util.conditions:validation-error () t))
        "不正な文字列でvalidation-errorを発生")
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer "12.34" :field "test")
              nil)
          (lisp-blog.util.conditions:validation-error () t))))

  (testing "safe-parse-positive-integer-error-message"
    (handler-case
        (lisp-blog.util.validation:safe-parse-positive-integer 0 :field "page")
      (lisp-blog.util.conditions:validation-error (e)
        (ok (search "page" (format nil "~A" e))
            "フィールド名が含まれる")
        (ok (search "positive" (format nil "~A" e))
            "'positive'が含まれる"))
      (:no-error ()
        (ok nil "validation-errorが発生しなかった")))

    (handler-case
        (lisp-blog.util.validation:safe-parse-positive-integer "not-a-number" :field "id")
      (lisp-blog.util.conditions:validation-error (e)
        (ok (search "id" (format nil "~A" e))
            "フィールド名が含まれる"))
      (:no-error ()
        (ok nil "validation-errorが発生しなかった"))))

  (testing "safe-parse-large-numbers"
    (ok (= 999999999 (lisp-blog.util.validation:safe-parse-integer 999999999 :field "test"))
        "大きな数値の処理")
    (ok (= 999999999 (lisp-blog.util.validation:safe-parse-integer "999999999" :field "test")))
    (ok (= 999999999 (lisp-blog.util.validation:safe-parse-positive-integer 999999999 :field "test"))))

  (testing "safe-parse-with-custom-field-names"
    (let ((field-names '("post_id" "user_id" "page" "per_page" "offset")))
      (dolist (field field-names)
        (handler-case
            (lisp-blog.util.validation:safe-parse-integer "invalid" :field field)
          (lisp-blog.util.conditions:validation-error (e)
            (ok (search field (format nil "~A" e))
                (format nil "フィールド名'~A'がエラーメッセージに含まれる" field)))
          (:no-error ()
            (ok nil (format nil "フィールド'~A'でvalidation-errorが発生しなかった" field)))))))

  (testing "bug5-prevents-unhandled-parse-errors"
    (let ((malicious-inputs '("<script>"
                              "'; DROP TABLE posts; --"
                              "../../../etc/passwd"
                              "NaN"
                              "Infinity"
                              "undefined"
                              "null"
                              ""
                              "  "
                              "\t\n")))
      (dolist (input malicious-inputs)
        (handler-case
            (lisp-blog.util.validation:safe-parse-integer input :field "test")
          (lisp-blog.util.conditions:validation-error ()
            (ok t (format nil "入力'~A'でvalidation-errorが発生" input)))
          (error (e)
            (ok nil (format nil "予期しないエラー: ~A (入力: '~A')" e input)))
          (:no-error ()
            (ok nil (format nil "入力'~A'でエラーが発生しなかった" input)))))))

  (testing "bug5-safe-defaults-for-pagination"
    (ok (null (lisp-blog.util.validation:safe-parse-integer nil :field "page"))
        "nilは許容される（デフォルト値を使用）")
    (ok (null (lisp-blog.util.validation:safe-parse-positive-integer nil :field "per_page")))

    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer "0" :field "page")
              nil)
          (lisp-blog.util.conditions:validation-error () t))
        "不正な値はvalidation-errorを発生")
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:safe-parse-positive-integer "-1" :field "per_page")
              nil)
          (lisp-blog.util.conditions:validation-error () t))))

  (testing "bug5-consistent-error-type"
    (let ((invalid-inputs '("abc" "12.34" "" " " :symbol)))
      (dolist (input invalid-inputs)
        (handler-case
            (lisp-blog.util.validation:safe-parse-integer input :field "test")
          (lisp-blog.util.conditions:validation-error ()
            (ok t (format nil "入力~A でvalidation-error" input)))
          (error (e)
            (ok nil (format nil "validation-error以外のエラー: ~A" (type-of e))))
          (:no-error ()
            (ok nil (format nil "エラーが発生しなかった: ~A" input))))))))

;;; ========================================
;;; Profile Validation Tests
;;; ========================================

(deftest url-validation-tests
  (testing "valid-https-url-p-accepts-valid-urls"
    (ok (lisp-blog.util.validation:valid-https-url-p "https://twitter.com/username")
        "Twitter URL")
    (ok (lisp-blog.util.validation:valid-https-url-p "https://github.com/user/repo")
        "GitHub URL")
    (ok (lisp-blog.util.validation:valid-https-url-p "https://example.com")
        "Simple URL")
    (ok (lisp-blog.util.validation:valid-https-url-p "https://sub.domain.co.jp/path?q=1")
        "URL with subdomain and query")
    (ok (lisp-blog.util.validation:valid-https-url-p "https://example.com/path/to/resource")
        "URL with path"))

  (testing "valid-https-url-p-rejects-http"
    (ok (not (lisp-blog.util.validation:valid-https-url-p "http://insecure.com"))
        "HTTP URL rejected")
    (ok (not (lisp-blog.util.validation:valid-https-url-p "http://example.com"))
        "HTTP example.com rejected"))

  (testing "valid-https-url-p-rejects-dangerous-protocols"
    (ok (not (lisp-blog.util.validation:valid-https-url-p "javascript:alert('XSS')"))
        "javascript: rejected")
    (ok (not (lisp-blog.util.validation:valid-https-url-p "data:text/html,<script>"))
        "data: rejected")
    (ok (not (lisp-blog.util.validation:valid-https-url-p "file:///etc/passwd"))
        "file: rejected")
    (ok (not (lisp-blog.util.validation:valid-https-url-p "vbscript:msgbox"))
        "vbscript: rejected"))

  (testing "valid-https-url-p-rejects-invalid-formats"
    (ok (not (lisp-blog.util.validation:valid-https-url-p ""))
        "Empty string rejected")
    (ok (not (lisp-blog.util.validation:valid-https-url-p nil))
        "nil rejected")
    (ok (not (lisp-blog.util.validation:valid-https-url-p "ftp://files.com"))
        "FTP rejected")
    (ok (not (lisp-blog.util.validation:valid-https-url-p "not-a-url"))
        "Plain text rejected"))

  (testing "valid-https-url-p-rejects-too-long"
    (let ((long-url (concatenate 'string "https://example.com/" (make-string 490 :initial-element #\a))))
      (ok (not (lisp-blog.util.validation:valid-https-url-p long-url))
          "URL over 500 chars rejected")))

  (testing "validate-https-url-throws-on-invalid"
    (ok (handler-case
            (progn
              (lisp-blog.util.validation:validate-https-url "http://insecure.com" "Twitter URL")
              nil)
          (lisp-blog.util.conditions:validation-error () t))
        "HTTP URL throws validation-error")

    (ok (handler-case
            (progn
              (lisp-blog.util.validation:validate-https-url "javascript:alert(1)" "GitHub URL")
              nil)
          (lisp-blog.util.conditions:validation-error () t))
        "javascript: throws validation-error"))

  (testing "validate-https-url-accepts-nil"
    (ok (null (lisp-blog.util.validation:validate-https-url nil "Twitter URL"))
        "nil URL is allowed (optional field)"))

  (testing "validate-https-url-accepts-valid"
    (ok (null (lisp-blog.util.validation:validate-https-url "https://example.com" "Website URL"))
        "Valid HTTPS URL accepted")))

(deftest xss-sanitization-tests
  (testing "sanitize-text-escapes-html-tags"
    (ok (string= "&lt;script&gt;alert(&#039;XSS&#039;)&lt;/script&gt;"
                 (lisp-blog.util.validation:sanitize-text "<script>alert('XSS')</script>"))
        "Script tag escaped")
    (ok (string= "&lt;b&gt;bold&lt;/b&gt;"
                 (lisp-blog.util.validation:sanitize-text "<b>bold</b>"))
        "Bold tag escaped"))

  (testing "sanitize-text-escapes-special-chars"
    (ok (string= "&amp;"
                 (lisp-blog.util.validation:sanitize-text "&"))
        "Ampersand escaped")
    (ok (string= "&lt;"
                 (lisp-blog.util.validation:sanitize-text "<"))
        "Less than escaped")
    (ok (string= "&gt;"
                 (lisp-blog.util.validation:sanitize-text ">"))
        "Greater than escaped")
    (ok (string= "&quot;"
                 (lisp-blog.util.validation:sanitize-text "\""))
        "Double quote escaped")
    (ok (string= "&#039;"
                 (lisp-blog.util.validation:sanitize-text "'"))
        "Single quote escaped"))

  (testing "sanitize-text-handles-nil"
    (ok (null (lisp-blog.util.validation:sanitize-text nil))
        "nil returns nil"))

  (testing "sanitize-text-preserves-normal-text"
    (ok (string= "Hello World"
                 (lisp-blog.util.validation:sanitize-text "Hello World"))
        "Normal text unchanged")
    (ok (string= "日本語テキスト"
                 (lisp-blog.util.validation:sanitize-text "日本語テキスト"))
        "Japanese text unchanged"))

  (testing "sanitize-bio-escapes-and-normalizes-newlines"
    (ok (string= (concatenate 'string "Line1" (string #\Newline) "Line2")
                 (lisp-blog.util.validation:sanitize-bio (concatenate 'string "Line1" (string #\Return) (string #\Newline) "Line2")))
        "CRLF normalized to LF")
    (ok (string= (concatenate 'string "Line1" (string #\Newline) "Line2")
                 (lisp-blog.util.validation:sanitize-bio (concatenate 'string "Line1" (string #\Return) "Line2")))
        "CR normalized to LF")
    (ok (string= (concatenate 'string "Line1" (string #\Newline) "Line2")
                 (lisp-blog.util.validation:sanitize-bio (concatenate 'string "Line1" (string #\Newline) "Line2")))
        "LF preserved"))

  (testing "sanitize-bio-escapes-html-in-multiline"
    (ok (string= (concatenate 'string "&lt;script&gt;" (string #\Newline) "alert(1)" (string #\Newline) "&lt;/script&gt;")
                 (lisp-blog.util.validation:sanitize-bio (concatenate 'string "<script>" (string #\Newline) "alert(1)" (string #\Newline) "</script>")))
        "Script tag escaped while preserving newlines"))

  (testing "sanitize-bio-handles-nil"
    (ok (null (lisp-blog.util.validation:sanitize-bio nil))
        "nil returns nil"))

  (testing "sanitize-bio-prevents-xss-attacks"
    (let ((xss-payloads '("<img src=x onerror=alert(1)>"
                          "<svg onload=alert(1)>"
                          "<a href=\"javascript:alert(1)\">click</a>"
                          "<div onmouseover=alert(1)>hover</div>")))
      (dolist (payload xss-payloads)
        (let ((sanitized (lisp-blog.util.validation:sanitize-bio payload)))
          (ok (not (search "<" sanitized))
              (format nil "XSS payload sanitized: ~A" payload)))))))

