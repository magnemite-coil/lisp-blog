(in-package :lisp-blog-test)

(deftest crypto-tests
  (testing "password-hashing"
    (let* ((password "password123")
           (hash (lisp-blog.util.crypto:hash-password password)))
      (ok (stringp hash))
      (ok (> (length hash) 0))
      (let ((hash2 (lisp-blog.util.crypto:hash-password password)))
        (ok (not (string= hash hash2))))))

  (testing "password-verification-success"
    (let* ((password "password123")
           (hash (lisp-blog.util.crypto:hash-password password)))
      (ok (lisp-blog.util.crypto:verify-password password hash))))

  (testing "password-verification-failure"
    (let* ((password "password123")
           (hash (lisp-blog.util.crypto:hash-password password)))
      (ok (not (lisp-blog.util.crypto:verify-password "wrongpassword" hash)))
      (ok (not (lisp-blog.util.crypto:verify-password "PASSWORD123" hash)))
      (ok (not (lisp-blog.util.crypto:verify-password "" hash)))))

  (testing "password-hash-format"
    (let ((hash (lisp-blog.util.crypto:hash-password "test")))
      (ok (find #\$ hash))
      (let ((parts (cl-ppcre:split "\\$" hash)))
        (ok (= 2 (length parts)))
        (ok (every (lambda (part) (> (length part) 0)) parts)))))

  (testing "password-hash-different-salts"
    (let ((password "samepassword"))
      (let ((hash1 (lisp-blog.util.crypto:hash-password password))
            (hash2 (lisp-blog.util.crypto:hash-password password))
            (hash3 (lisp-blog.util.crypto:hash-password password)))
        (ok (not (string= hash1 hash2)))
        (ok (not (string= hash2 hash3)))
        (ok (not (string= hash1 hash3)))
        (ok (lisp-blog.util.crypto:verify-password password hash1))
        (ok (lisp-blog.util.crypto:verify-password password hash2))
        (ok (lisp-blog.util.crypto:verify-password password hash3)))))

  (testing "password-empty-string"
    (let ((hash (lisp-blog.util.crypto:hash-password "")))
      (ok (stringp hash))
      (ok (> (length hash) 0))
      (ok (lisp-blog.util.crypto:verify-password "" hash))))

  (testing "password-long-string"
    (let* ((long-password (make-string 1000 :initial-element #\a))
           (hash (lisp-blog.util.crypto:hash-password long-password)))
      (ok (stringp hash))
      (ok (lisp-blog.util.crypto:verify-password long-password hash))))

  (testing "password-special-characters"
    (let* ((password "p@ssw0rd!#$%^&*()")
           (hash (lisp-blog.util.crypto:hash-password password)))
      (ok (lisp-blog.util.crypto:verify-password password hash))
      (ok (not (lisp-blog.util.crypto:verify-password "p@ssw0rd" hash)))))

  (testing "password-unicode-characters"
    (let* ((password "パスワード123")
           (hash (lisp-blog.util.crypto:hash-password password)))
      (ok (lisp-blog.util.crypto:verify-password password hash))
      (ok (not (lisp-blog.util.crypto:verify-password "パスワード" hash))))))
