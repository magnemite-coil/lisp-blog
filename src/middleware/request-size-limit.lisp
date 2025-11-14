(in-package :cl-user)
(defpackage lisp-blog.middleware.request-size-limit
  (:use :cl)
  (:import-from :lisp-blog.util.json
                :json-error-with-code)
  (:export :request-size-limit-middleware
           :*default-max-size*))
(in-package :lisp-blog.middleware.request-size-limit)

;;; 設定

(defparameter *default-max-size* (* 5 1024 1024)
  "デフォルトの最大リクエストサイズ（5MB）")

;;; ヘルパー関数

(defun get-content-length (env)
  "envからContent-Lengthヘッダーを取得（整数）

   引数:
     env - Lackリクエスト環境

   戻り値:
     Content-Length（整数） または NIL"
  (let ((content-length-str (getf env :content-length)))
    (when content-length-str
      (handler-case
          (parse-integer content-length-str :junk-allowed nil)
        (error ()
          nil)))))

(defun make-payload-too-large-response (max-size actual-size)
  "413 Payload Too Largeエラーレスポンスを生成

   引数:
     max-size - 最大許容サイズ（バイト）
     actual-size - 実際のリクエストサイズ（バイト）

   戻り値:
     (status headers body) のリスト"
  (multiple-value-bind (json status headers)
      (lisp-blog.util.json:json-error-with-code
       "PAYLOAD_TOO_LARGE"
       (format nil "Request body exceeds ~A bytes (Content-Length: ~A)" max-size actual-size)
       :status 413)
    (list status headers (list json))))

;;; ミドルウェア本体

(defun request-size-limit-middleware (app &key (max-size *default-max-size*))
  "リクエストサイズ制限ミドルウェア（Layer 1: Content-Lengthチェック）

   引数:
     app - 次のミドルウェアまたはアプリケーション
     max-size - 最大許容サイズ（バイト、デフォルト5MB）

   戻り値:
     ミドルウェア関数

   動作:
     1. Content-Lengthヘッダーをチェック
     2. max-sizeを超える場合は413 Payload Too Largeを返す
     3. 範囲内の場合は次のミドルウェア/アプリケーションを呼び出す

   セキュリティ効果:
     - DoS攻撃対策: 大容量ファイルを受信する前に拒否
     - メモリ節約: 不要なデータ受信を回避
     - 早期エラー: クライアントに即座にエラーを返す

   使用方法:
     (lack:builder
      (:request-size-limit :max-size (* 5 1024 1024))
      app)

   注意:
     - Layer 1（Content-Lengthチェック）: データ受信前の事前チェック
     - Layer 2（実データサイズチェック）: アプリケーション層で実装
     - 両方のチェックを併用することで、Content-Length偽装攻撃を防ぐ"
  (lambda (env)
    (let ((content-length (get-content-length env)))
      (if (and content-length (> content-length max-size))
          ;; Content-Lengthが制限を超えている場合は413エラー
          (make-payload-too-large-response max-size content-length)
          ;; 範囲内の場合は次のミドルウェア/アプリケーションを呼び出す
          (funcall app env)))))
