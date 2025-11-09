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
