(in-package :lisp-blog-test)

(def-suite cors-middleware-tests
  :description "CORSミドルウェアのテストスイート"
  :in lisp-blog-test-suite)

(in-suite cors-middleware-tests)

;;; テストヘルパー

(defun make-test-app (&optional (response '(200 nil ("OK"))))
  "テスト用のアプリケーションを作成"
  (lambda (env)
    (declare (ignore env))
    response))

(defun make-cors-test-env (&key (method :get) (path "/test") headers)
  "テスト用の環境を作成"
  `(:request-method ,method
    :path-info ,path
    :headers ,(or headers '())))

(defun apply-cors-middleware (app env)
  "CORSミドルウェアを適用してレスポンスを取得"
  (let ((wrapped-app (lisp-blog.middleware.cors:cors-middleware app)))
    (funcall wrapped-app env)))

;;; 基本的なCORSヘッダーのテスト

(test test-cors-origin-header-present
  "Access-Control-Allow-Originヘッダーが設定される"
  (let* ((app (make-test-app))
         (env (make-cors-test-env))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore status body))
      (is (string= "http://localhost:5173"
                   (getf headers :access-control-allow-origin))
          "Originヘッダーが正しく設定される"))))

(test test-cors-credentials-header-present
  "Access-Control-Allow-Credentialsヘッダーが設定される"
  (let* ((app (make-test-app))
         (env (make-cors-test-env))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore status body))
      (is (string= "true"
                   (getf headers :access-control-allow-credentials))
          "Credentialsヘッダーがtrueに設定される"))))

(test test-cors-methods-header-present
  "Access-Control-Allow-Methodsヘッダーが設定される"
  (let* ((app (make-test-app))
         (env (make-cors-test-env))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore status body))
      (let ((methods (getf headers :access-control-allow-methods)))
        (is (not (null methods)) "Methodsヘッダーが存在する")
        (is (search "GET" methods) "GETメソッドが含まれる")
        (is (search "POST" methods) "POSTメソッドが含まれる")
        (is (search "PUT" methods) "PUTメソッドが含まれる")
        (is (search "DELETE" methods) "DELETEメソッドが含まれる")
        (is (search "OPTIONS" methods) "OPTIONSメソッドが含まれる")))))

(test test-cors-headers-header-present
  "Access-Control-Allow-Headersヘッダーが設定される"
  (let* ((app (make-test-app))
         (env (make-cors-test-env))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore status body))
      (let ((allowed-headers (getf headers :access-control-allow-headers)))
        (is (not (null allowed-headers)) "Headersヘッダーが存在する")
        (is (search "Content-Type" allowed-headers) "Content-Typeが含まれる")
        (is (search "Authorization" allowed-headers) "Authorizationが含まれる")
        (is (search "Cookie" allowed-headers) "Cookieが含まれる")))))

;;; OPTIONSリクエスト（プリフライト）のテスト

(test test-cors-options-request-handling
  "OPTIONSリクエストでもCORSヘッダーが設定される"
  (let* ((app (make-test-app '(200 nil ("OK"))))
         (env (make-cors-test-env :method :options))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore body))
      (is (= 200 status) "OPTIONSリクエストが正常に処理される")
      (is (getf headers :access-control-allow-origin)
          "OPTIONSリクエストでもOriginヘッダーが設定される")
      (is (getf headers :access-control-allow-methods)
          "OPTIONSリクエストでもMethodsヘッダーが設定される"))))

;;; 既存ヘッダーの保護テスト

(test test-cors-preserves-existing-headers
  "既存のCORSヘッダーは上書きされない"
  (let* ((existing-origin "https://custom.example.com")
         (app (make-test-app `(200
                              (:access-control-allow-origin ,existing-origin
                               :content-type "application/json")
                              ("OK"))))
         (env (make-cors-test-env))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore status body))
      (is (string= existing-origin
                   (getf headers :access-control-allow-origin))
          "既存のOriginヘッダーは保持される")
      (is (string= "application/json"
                   (getf headers :content-type))
          "他のヘッダーも保持される"))))

;;; エラーレスポンスのテスト

(test test-cors-on-error-response
  "エラーレスポンスでもCORSヘッダーが設定される"
  (let* ((app (make-test-app '(404 nil ("Not Found"))))
         (env (make-cors-test-env))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore body))
      (is (= 404 status) "エラーステータスが保持される")
      (is (getf headers :access-control-allow-origin)
          "404エラーでもCORSヘッダーが設定される"))))

;;; 複数リクエストのテスト

(test test-cors-multiple-requests
  "複数のリクエストで一貫してCORSヘッダーが設定される"
  (let ((app (make-test-app)))
    (dotimes (i 3)
      (let* ((env (make-cors-test-env :path (format nil "/test~A" i)))
             (response (apply-cors-middleware app env)))
        (destructuring-bind (status headers body) response
          (declare (ignore status body))
          (is (getf headers :access-control-allow-origin)
              (format nil "リクエスト~Aでもヘッダーが設定される" i)))))))

;;; セキュリティ関連のテスト

(test test-cors-hardcoded-origin-warning
  "ハードコードされたOriginについての警告テスト"
  ;; 現在の実装はハードコードされているため、これは設計上の問題として記録
  (let* ((app (make-test-app))
         (env (make-cors-test-env))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore status body))
      (is (string= "http://localhost:5173"
                   (getf headers :access-control-allow-origin))
          "WARNING: Origin is hardcoded - should be configurable via environment"))))

(test test-cors-credentials-security
  "Credentialsとワイルドカードの組み合わせをチェック"
  ;; credentials: true と origin: * の組み合わせは禁止されるべき
  (let* ((app (make-test-app))
         (env (make-cors-test-env))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore status body))
      (let ((origin (getf headers :access-control-allow-origin))
            (credentials (getf headers :access-control-allow-credentials)))
        (when (string= credentials "true")
          (is (not (string= origin "*"))
              "credentials: trueの時、originは*であってはならない"))))))

;;; パフォーマンステスト

(test test-cors-header-copying-performance
  "ヘッダーのコピーが適切に行われる"
  (let* ((original-headers '(:content-type "text/html"
                            :cache-control "no-cache"))
         (app (make-test-app `(200 ,original-headers ("OK"))))
         (env (make-cors-test-env))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore status body))
      ;; 元のヘッダーが保持されている
      (is (string= "text/html" (getf headers :content-type)))
      (is (string= "no-cache" (getf headers :cache-control)))
      ;; CORSヘッダーが追加されている
      (is (getf headers :access-control-allow-origin)))))

;;; 異なるパスでのテスト

(test test-cors-different-paths
  "異なるパスでもCORSヘッダーが設定される"
  (let ((app (make-test-app))
        (paths '("/api/users" "/api/posts" "/auth/login" "/")))
    (dolist (path paths)
      (let* ((env (make-cors-test-env :path path))
             (response (apply-cors-middleware app env)))
        (destructuring-bind (status headers body) response
          (declare (ignore status body))
          (is (getf headers :access-control-allow-origin)
              (format nil "パス ~A でもCORSヘッダーが設定される" path)))))))

;;; HTTPメソッド別テスト

(test test-cors-different-methods
  "異なるHTTPメソッドでもCORSヘッダーが設定される"
  (let ((app (make-test-app))
        (methods '(:get :post :put :delete :options :head)))
    (dolist (method methods)
      (let* ((env (make-cors-test-env :method method))
             (response (apply-cors-middleware app env)))
        (destructuring-bind (status headers body) response
          (declare (ignore status body))
          (is (getf headers :access-control-allow-origin)
              (format nil "~Aメソッドでもヘッダーが設定される" method)))))))

;;; Max-Ageヘッダーのテスト（将来の拡張用）

(test test-cors-max-age-header-missing
  "Access-Control-Max-Ageヘッダーの設定確認（現在は未実装）"
  (let* ((app (make-test-app))
         (env (make-cors-test-env :method :options))
         (response (apply-cors-middleware app env)))
    (destructuring-bind (status headers body) response
      (declare (ignore status body))
      ;; 現在の実装では設定されていないが、将来的には設定すべき
      (let ((max-age (getf headers :access-control-max-age)))
        (if max-age
            (is (numberp (parse-integer max-age :junk-allowed t))
                "Max-Ageは数値であるべき")
            (pass "Max-Ageヘッダーは現在未実装"))))))