(defsystem "lisp-blog-test"
  :version "0.1.0"
  :author "Your Name"
  :license "MIT"
  :depends-on (:lisp-blog :rove)
  :components ((:module "test"
                :components
                ((:file "setup")
                 (:file "fixtures" :depends-on ("setup"))
                 (:module "util"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "crypto-test")
                   (:file "json-test")
                   (:file "env-test")
                   (:file "error-test")
                   (:file "conditions-test")
                   (:file "validation-test")
                   (:file "csrf-test")
                   (:file "aws-profile-test")
                   (:file "aws-s3-test")))
                 (:module "model"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "user-test")
                   (:file "post-test")))
                 (:module "service"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "post-test")
                   (:file "avatar-test")
                   (:file "profile-test")))
                 (:module "middleware"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "rate-limit-test")))
                 (:module "handler"
                  :depends-on ("setup" "fixtures")
                  :components
                  ((:file "auth-test")
                   (:file "input-validation-test")
                   (:file "pagination-test")
                   (:file "oauth-test")
                   (:file "error-integration-test")
                   (:file "avatar-test"))))))
  :description "Test system for lisp-blog (Rove)"

  ;; Roveのテストはrove:runで実行する
  :perform (test-op (op c)
             (symbol-call :rove :run c)))
