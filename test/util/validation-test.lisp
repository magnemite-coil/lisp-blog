(in-package :lisp-blog-test)

;;; 入力値バリデーション関数のテストスイート

(def-suite validation-tests
  :description "入力値バリデーション関数のテスト（Bug #5対応）"
  :in lisp-blog-test-suite)

(in-suite validation-tests)

;;; safe-parse-integer のテスト

(test safe-parse-integer-with-nil
  "nilを渡した場合はnilを返す"
  (is (null (lisp-blog.util.validation:safe-parse-integer nil :field "test"))))

(test safe-parse-integer-with-integer
  "既に整数の場合はそのまま返す"
  (is (= 42 (lisp-blog.util.validation:safe-parse-integer 42 :field "test")))
  (is (= -10 (lisp-blog.util.validation:safe-parse-integer -10 :field "test")))
  (is (= 0 (lisp-blog.util.validation:safe-parse-integer 0 :field "test"))))

(test safe-parse-integer-with-valid-string
  "正しい数値文字列をパース"
  (is (= 123 (lisp-blog.util.validation:safe-parse-integer "123" :field "test")))
  (is (= -456 (lisp-blog.util.validation:safe-parse-integer "-456" :field "test")))
  (is (= 0 (lisp-blog.util.validation:safe-parse-integer "0" :field "test"))))

(test safe-parse-integer-with-invalid-string
  "不正な文字列でvalidation-errorを発生"
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer "abc" :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer "12.34" :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer "12 34" :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer "" :field "test")))

(test safe-parse-integer-with-non-string-non-integer
  "文字列でも整数でもない型でvalidation-errorを発生"
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer 12.5 :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer :symbol :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer '(1 2 3) :field "test")))

(test safe-parse-integer-error-message-includes-field
  "エラーメッセージにフィールド名が含まれる"
  (handler-case
      (lisp-blog.util.validation:safe-parse-integer "invalid" :field "post_id")
    (lisp-blog.util.conditions:validation-error (e)
      (is (search "post_id" (format nil "~A" e))
          "エラーメッセージにフィールド名が含まれる"))
    (:no-error ()
      (fail "validation-errorが発生しなかった"))))

(test safe-parse-integer-with-whitespace
  "前後の空白を含む文字列でエラー"
  ;; parse-integerの:junk-allowed nilでは空白も不正とみなす
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer " 123 " :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer "  456" :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer "789  " :field "test")))

(test safe-parse-integer-with-special-characters
  "特殊文字を含む文字列でエラー"
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer "12<script>" :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer "34'; DROP TABLE" :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-integer "../etc/passwd" :field "test")))

;;; safe-parse-positive-integer のテスト

(test safe-parse-positive-integer-with-nil
  "nilを渡した場合はnilを返す"
  (is (null (lisp-blog.util.validation:safe-parse-positive-integer nil :field "test"))))

(test safe-parse-positive-integer-with-positive-integer
  "正の整数の場合はそのまま返す"
  (is (= 1 (lisp-blog.util.validation:safe-parse-positive-integer 1 :field "test")))
  (is (= 42 (lisp-blog.util.validation:safe-parse-positive-integer 42 :field "test")))
  (is (= 9999 (lisp-blog.util.validation:safe-parse-positive-integer 9999 :field "test"))))

(test safe-parse-positive-integer-with-zero
  "0でvalidation-errorを発生"
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer 0 :field "test")))

(test safe-parse-positive-integer-with-negative
  "負の数でvalidation-errorを発生"
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer -1 :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer -100 :field "test")))

(test safe-parse-positive-integer-with-valid-string
  "正の数値文字列をパース"
  (is (= 123 (lisp-blog.util.validation:safe-parse-positive-integer "123" :field "test")))
  (is (= 1 (lisp-blog.util.validation:safe-parse-positive-integer "1" :field "test"))))

(test safe-parse-positive-integer-with-zero-string
  "文字列'0'でvalidation-errorを発生"
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer "0" :field "test")))

(test safe-parse-positive-integer-with-negative-string
  "負の数値文字列でvalidation-errorを発生"
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer "-1" :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer "-999" :field "test")))

(test safe-parse-positive-integer-with-invalid-string
  "不正な文字列でvalidation-errorを発生"
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer "abc" :field "test"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer "12.34" :field "test")))

(test safe-parse-positive-integer-error-message
  "エラーメッセージが適切"
  (handler-case
      (lisp-blog.util.validation:safe-parse-positive-integer 0 :field "page")
    (lisp-blog.util.conditions:validation-error (e)
      (is (search "page" (format nil "~A" e))
          "フィールド名が含まれる")
      (is (search "positive" (format nil "~A" e))
          "'positive'が含まれる"))
    (:no-error ()
      (fail "validation-errorが発生しなかった")))

  (handler-case
      (lisp-blog.util.validation:safe-parse-positive-integer "not-a-number" :field "id")
    (lisp-blog.util.conditions:validation-error (e)
      (is (search "id" (format nil "~A" e))
          "フィールド名が含まれる"))
    (:no-error ()
      (fail "validation-errorが発生しなかった"))))

;;; エッジケース

(test safe-parse-large-numbers
  "大きな数値の処理"
  (is (= 999999999 (lisp-blog.util.validation:safe-parse-integer 999999999 :field "test")))
  (is (= 999999999 (lisp-blog.util.validation:safe-parse-integer "999999999" :field "test")))
  (is (= 999999999 (lisp-blog.util.validation:safe-parse-positive-integer 999999999 :field "test"))))

(test safe-parse-with-custom-field-names
  "様々なフィールド名でのエラーメッセージ"
  (let ((field-names '("post_id" "user_id" "page" "per_page" "offset")))
    (dolist (field field-names)
      (handler-case
          (lisp-blog.util.validation:safe-parse-integer "invalid" :field field)
        (lisp-blog.util.conditions:validation-error (e)
          (is (search field (format nil "~A" e))
              (format nil "フィールド名'~A'がエラーメッセージに含まれる" field)))
        (:no-error ()
          (fail (format nil "フィールド'~A'でvalidation-errorが発生しなかった" field)))))))

;;; Bug #5: parse-integerエラーハンドリング欠如の修正確認

(test bug5-prevents-unhandled-parse-errors
  "Bug #5: 不正な入力でアプリケーションがクラッシュしないことを確認"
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
      ;; safe-parse-integerは適切にエラーハンドリングする
      (handler-case
          (lisp-blog.util.validation:safe-parse-integer input :field "test")
        (lisp-blog.util.conditions:validation-error ()
          (pass (format nil "入力'~A'でvalidation-errorが発生" input)))
        (error (e)
          (fail (format nil "予期しないエラー: ~A (入力: '~A')" e input)))
        (:no-error ()
          (fail (format nil "入力'~A'でエラーが発生しなかった" input)))))))

(test bug5-safe-defaults-for-pagination
  "Bug #4とBug #5: ページネーションパラメータの安全なデフォルト値"
  ;; nilは許容される（デフォルト値を使用）
  (is (null (lisp-blog.util.validation:safe-parse-integer nil :field "page")))
  (is (null (lisp-blog.util.validation:safe-parse-positive-integer nil :field "per_page")))

  ;; 不正な値はvalidation-errorを発生
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer "0" :field "page"))
  (signals lisp-blog.util.conditions:validation-error
    (lisp-blog.util.validation:safe-parse-positive-integer "-1" :field "per_page")))

(test bug5-consistent-error-type
  "Bug #5: エラーの型が一貫している"
  ;; すべてのエラーがvalidation-errorであることを確認
  (let ((invalid-inputs '("abc" "12.34" "" " " :symbol)))
    (dolist (input invalid-inputs)
      (handler-case
          (lisp-blog.util.validation:safe-parse-integer input :field "test")
        (lisp-blog.util.conditions:validation-error ()
          (pass (format nil "入力~A でvalidation-error" input)))
        (error (e)
          (fail (format nil "validation-error以外のエラー: ~A" (type-of e))))
        (:no-error ()
          (fail (format nil "エラーが発生しなかった: ~A" input)))))))
