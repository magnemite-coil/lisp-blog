(in-package :cl-user)
(defpackage lisp-blog.util.validation
  (:use :cl)
  (:import-from :cl-ppcre :scan :regex-replace-all)
  (:import-from :lisp-blog.util.conditions
                :validation-error)
  (:export :safe-parse-integer
           :safe-parse-positive-integer
           ;; Profile validation
           :valid-https-url-p
           :validate-https-url
           :sanitize-text
           :sanitize-bio))
(in-package :lisp-blog.util.validation)

(defun safe-parse-integer (value &key (field "value"))
  "安全に整数をパース

   引数:
     value - パース対象の値（文字列、整数、またはnil）
     field - エラー時に表示するフィールド名

   戻り値:
     整数値、またはnil（valueがnilの場合）

   エラー:
     validation-error - パースに失敗した場合"
  (cond
    ;; nil の場合はそのまま返す
    ((null value) nil)

    ;; 既に整数の場合はそのまま返す
    ((integerp value) value)

    ;; 文字列の場合はパースを試みる
    ((stringp value)
     (handler-case
         (parse-integer value :junk-allowed nil)
       (error ()
         (error 'validation-error
                :message (format nil "Invalid ~A: must be an integer" field)
                :field field))))

    ;; それ以外の型はエラー
    (t
     (error 'validation-error
            :message (format nil "Invalid ~A: must be an integer or string" field)
            :field field))))

(defun safe-parse-positive-integer (value &key (field "value"))
  "安全に正の整数をパース

   引数:
     value - パース対象の値
     field - エラー時に表示するフィールド名

   戻り値:
     正の整数値、またはnil（valueがnilの場合）

   エラー:
     validation-error - パースに失敗、または値が正でない場合"
  (let ((parsed (safe-parse-integer value :field field)))
    (when (and parsed (<= parsed 0))
      (error 'validation-error
             :message (format nil "Invalid ~A: must be a positive integer" field)
             :field field))
    parsed))

;;; ========================================
;;; Profile Validation Functions
;;; ========================================

(defun valid-https-url-p (url)
  "Check if URL is a valid HTTPS URL (whitelist approach)

   Allowed: https://example.com, https://sub.domain.co.jp/path?q=1
   Rejected: http://insecure.com, javascript:alert(1), data:text/html,..."
  (and url
       (stringp url)
       (> (length url) 0)
       (<= (length url) 500)
       ;; Only allow HTTPS protocol
       (scan "^https://[a-zA-Z0-9.-]+\\.[a-zA-Z]{2,}(/.*)?$" url)
       ;; Reject dangerous patterns
       (not (scan "(?i)javascript:" url))
       (not (scan "(?i)data:" url))
       (not (scan "(?i)file:" url))
       (not (scan "(?i)vbscript:" url))))

(defun validate-https-url (url field-name)
  "Validate URL (throws exception on error)"
  (when url
    ;; Length check
    (when (> (length url) 500)
      (error 'validation-error
             :message (format nil "~A must be 500 characters or less" field-name)
             :field field-name))
    ;; Format check
    (unless (valid-https-url-p url)
      (error 'validation-error
             :message (format nil "~A must be a valid HTTPS URL (http:// and javascript: are not allowed)" field-name)
             :field field-name))))

(defun html-escape-char (char)
  "Escape a single character for HTML"
  (case char
    (#\< "&lt;")
    (#\> "&gt;")
    (#\& "&amp;")
    (#\" "&quot;")
    (#\' "&#039;")
    (otherwise (string char))))

(defun sanitize-text (text)
  "Escape text for HTML (XSS prevention)

   < -> &lt;
   > -> &gt;
   & -> &amp;
   \" -> &quot;
   ' -> &#039;"
  (when text
    (with-output-to-string (out)
      (loop for char across text
            do (write-string (html-escape-char char) out)))))

(defun sanitize-bio (bio)
  "Sanitize bio text (preserve newlines, escape HTML tags)"
  (when bio
    ;; Escape HTML tags
    (let ((escaped (sanitize-text bio)))
      ;; Normalize newlines to LF
      (regex-replace-all "\\r\\n|\\r" escaped (string #\Newline)))))
