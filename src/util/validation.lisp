(in-package :cl-user)
(defpackage lisp-blog.util.validation
  (:use :cl)
  (:import-from :lisp-blog.util.conditions
                :validation-error)
  (:export :safe-parse-integer
           :safe-parse-positive-integer))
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
