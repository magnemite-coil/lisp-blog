(in-package :lisp-blog-test)

;;; CSRF トークン生成・検証のテストスイート

(deftest csrf-util-tests
  (testing "generate-csrf-token - 32文字の16進数文字列を生成"
    (let ((token (lisp-blog.util.csrf:generate-csrf-token)))
      ;; 32文字の16進数文字列
      (ok (= 32 (length token)))
      (ok (cl-ppcre:scan "^[a-f0-9]{32}$" token))))

  (testing "generate-csrf-token - ユニークなトークンを生成"
    (let ((token1 (lisp-blog.util.csrf:generate-csrf-token))
          (token2 (lisp-blog.util.csrf:generate-csrf-token)))
      ;; 異なるトークンが生成される
      (ok (not (string= token1 token2)))))

  (testing "generate-csrf-token - 複数回実行してもユニーク性を保つ"
    (let ((tokens (loop repeat 10
                        collect (lisp-blog.util.csrf:generate-csrf-token))))
      ;; すべてのトークンが異なる
      (ok (= 10 (length (remove-duplicates tokens :test #'string=))))))

  (testing "verify-csrf-token - 一致するトークンでTを返す"
    (let ((token "a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b"))
      (ok (lisp-blog.util.csrf:verify-csrf-token token token))))

  (testing "verify-csrf-token - 不一致のトークンでNILを返す"
    (let ((token "a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b"))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token token "different")))))

  (testing "verify-csrf-token - NILトークンでNILを返す"
    (let ((token "a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b"))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token nil token)))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token token nil)))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token nil nil)))))

  (testing "verify-csrf-token - 空文字列トークンでNILを返す"
    (let ((token "a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b"))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token "" token)))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token token "")))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token "" "")))))

  (testing "verify-csrf-token - 大文字小文字を区別"
    (let ((token1 "a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b")
          (token2 "A3F9E2B17C4D8E5F6A1B2C3D4E5F6A7B"))
      ;; 大文字と小文字は異なるトークンとして扱われる
      (ok (not (lisp-blog.util.csrf:verify-csrf-token token1 token2)))))

  (testing "verify-csrf-token - 前後の空白を含むトークンは不一致"
    (let ((token "a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b"))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token token (format nil " ~A" token))))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token token (format nil "~A " token))))
      (ok (not (lisp-blog.util.csrf:verify-csrf-token token (format nil " ~A " token))))))

  (testing "generate-csrf-token - エントロピーの検証（統計的テスト）"
    ;; 生成されたトークンに偏りがないか簡易チェック
    (let* ((tokens (loop repeat 100
                         collect (lisp-blog.util.csrf:generate-csrf-token)))
           ;; 最初の文字の分布をチェック
           (first-chars (mapcar (lambda (token) (char token 0)) tokens))
           (unique-first-chars (remove-duplicates first-chars)))
      ;; 少なくとも5種類以上の文字が最初に出現するはず（偏りチェック）
      (ok (>= (length unique-first-chars) 5)))))
