(defsystem "lisp-blog-old-test"
  :version "0.1.0"
  :author "Your Name"
  :license "MIT"
  :depends-on (:lisp-blog :fiveam)
  :components ((:module "old_test"
                :components
                ((:file "setup")
                 (:file "fixtures" :depends-on ("setup"))
                 (:module "util"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "crypto-test")
                   (:file "json-test")
                   (:file "conditions-test")
                   (:file "error-test")
                   (:file "env-test")
                   (:file "http-client-test")
                   (:file "oauth-test")
                   (:file "rate-limiter-test")
                   (:file "validation-test")))
                 (:module "model"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "user-test")
                   (:file "post-test")))
                 (:module "middleware"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "session-test")
                   (:file "rate-limit-test")
                   (:file "cors-test")))
                 (:module "service"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "auth-test")
                   (:file "post-test")
                   (:file "post-error-test")
                   (:file "oauth-test")))
                 (:module "handler"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "auth-test")
                   (:file "post-test")
                   (:file "oauth-test")
                   (:file "error-integration-test")
                   (:file "input-validation-test")
                   (:file "pagination-test"))))))
  :description "FiveAm test system for lisp-blog (archived)"

  ;; テスト実行前のフック: 環境セットアップ
  :perform (test-op :before (op c)
             (format t "~%=== テスト環境のセットアップを開始 ===~%")
             (symbol-call :lisp-blog-test :setup-test-environment))

  ;; テスト実行本体
  :perform (test-op (op c)
             (symbol-call :lisp-blog-test :run-tests))

  ;; テスト実行後のフック: 環境クリーンアップ
  :perform (test-op :after (op c)
             (format t "~%=== テスト環境のクリーンアップを開始 ===~%")
             (symbol-call :lisp-blog-test :teardown-test-environment)))
