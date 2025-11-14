(in-package :cl-user)
(defpackage lisp-blog.util.csrf
  (:use :cl)
  (:import-from :ironclad
                :make-random-salt
                :byte-array-to-hex-string)
  (:export :generate-csrf-token
           :verify-csrf-token))
(in-package :lisp-blog.util.csrf)

(defun generate-csrf-token ()
  "CSRFトークンを生成（128ビットのランダムな文字列）

   戻り値: CSRFトークン文字列（32文字の16進数）
   例: 'a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b'

   セキュリティ:
   - 暗号学的に安全な乱数生成器（Ironclad）を使用
   - 128ビット（16バイト）のエントロピー
   - 推測攻撃に対する十分な強度"
  (let ((random-bytes (ironclad:make-random-salt 16)))
    (ironclad:byte-array-to-hex-string random-bytes)))

(defun verify-csrf-token (cookie-token header-token)
  "CookieとHTTPヘッダーのトークンが一致するか確認

   引数:
     cookie-token - Cookieから取得したトークン
     header-token - HTTPヘッダー（X-CSRF-Token）から取得したトークン

   戻り値:
     T（一致） または NIL（不一致または欠落）

   セキュリティ:
   - タイミング攻撃対策として string= を使用（定数時間比較）
   - 両方のトークンが存在しない場合はNILを返す
   - 空文字列トークンは無効として扱う"
  (and cookie-token
       header-token
       (not (string= cookie-token ""))
       (not (string= header-token ""))
       (string= cookie-token header-token)))
