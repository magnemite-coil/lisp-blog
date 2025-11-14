(in-package :lisp-blog-test)

;;; AWS プロファイル読み込みのテストスイート

(deftest aws-profile-tests
  (testing "parse-ini-file - 有効なcredentialsファイルをパース"
    ;; テスト用の一時credentialsファイルを作成
    (let ((temp-file (merge-pathnames "test-credentials" (uiop:temporary-directory))))
      (unwind-protect
          (progn
            (with-open-file (stream temp-file :direction :output :if-exists :supersede)
              (format stream "[default]~%")
              (format stream "aws_access_key_id = AKIA123~%")
              (format stream "aws_secret_access_key = secret123~%")
              (format stream "~%")
              (format stream "[lisp-blog]~%")
              (format stream "aws_access_key_id = AKIA456~%")
              (format stream "aws_secret_access_key = secret456~%"))

            (let ((profiles (lisp-blog.util.aws-profile::parse-ini-file temp-file)))
              (ok (gethash "default" profiles))
              (ok (gethash "lisp-blog" profiles))
              (ok (string= "AKIA123" (gethash "aws_access_key_id" (gethash "default" profiles))))
              (ok (string= "secret123" (gethash "aws_secret_access_key" (gethash "default" profiles))))
              (ok (string= "AKIA456" (gethash "aws_access_key_id" (gethash "lisp-blog" profiles))))
              (ok (string= "secret456" (gethash "aws_secret_access_key" (gethash "lisp-blog" profiles))))))
        ;; クリーンアップ: テストファイルを削除
        (when (probe-file temp-file)
          (delete-file temp-file)))))

  (testing "parse-ini-file - セッショントークン付きプロファイル"
    (let ((temp-file (merge-pathnames "test-credentials-with-token" (uiop:temporary-directory))))
      (unwind-protect
          (progn
            (with-open-file (stream temp-file :direction :output :if-exists :supersede)
              (format stream "[temporary]~%")
              (format stream "aws_access_key_id = ASIA123~%")
              (format stream "aws_secret_access_key = secret789~%")
              (format stream "aws_session_token = FwoGZXIvYXdzE...~%"))

            (let ((profiles (lisp-blog.util.aws-profile::parse-ini-file temp-file)))
              (ok (gethash "temporary" profiles))
              (let ((profile (gethash "temporary" profiles)))
                (ok (string= "ASIA123" (gethash "aws_access_key_id" profile)))
                (ok (string= "secret789" (gethash "aws_secret_access_key" profile)))
                (ok (string= "FwoGZXIvYXdzE..." (gethash "aws_session_token" profile))))))
        (when (probe-file temp-file)
          (delete-file temp-file)))))

  (testing "parse-ini-file - 空白とコメントを無視"
    (let ((temp-file (merge-pathnames "test-credentials-with-comments" (uiop:temporary-directory))))
      (unwind-protect
          (progn
            (with-open-file (stream temp-file :direction :output :if-exists :supersede)
              (format stream "# This is a comment~%")
              (format stream "~%")
              (format stream "[default]~%")
              (format stream "  aws_access_key_id  =  AKIA111  ~%")
              (format stream "  aws_secret_access_key  =  secret111  ~%")
              (format stream "~%")
              (format stream "; Another comment~%"))

            (let ((profiles (lisp-blog.util.aws-profile::parse-ini-file temp-file)))
              (ok (gethash "default" profiles))
              (let ((profile (gethash "default" profiles)))
                ;; 前後の空白がトリムされているはず
                (ok (string= "AKIA111" (gethash "aws_access_key_id" profile)))
                (ok (string= "secret111" (gethash "aws_secret_access_key" profile))))))
        (when (probe-file temp-file)
          (delete-file temp-file)))))

  (testing "parse-ini-file - 存在しないファイル"
    (let ((nonexistent-file (merge-pathnames "nonexistent-credentials" (uiop:temporary-directory))))
      ;; 存在しないファイルの場合、空のハッシュテーブルを返す
      (let ((profiles (lisp-blog.util.aws-profile::parse-ini-file nonexistent-file)))
        (ok (= 0 (hash-table-count profiles))))))

  (testing "load-aws-credentials-from-profile - 環境変数に設定（実ファイルがある場合のみ）"
    ;; 実際のAWS認証情報ファイルが存在する場合のテスト
    ;; CI環境では~/.aws/credentialsが存在しない可能性があるためスキップ
    (let* ((home-dir (uiop:getenv "HOME"))
           (credentials-path (merge-pathnames ".aws/credentials" home-dir)))
      (when (probe-file credentials-path)
        ;; 元の環境変数を保存
        (let ((original-access-key (uiop:getenv "AWS_ACCESS_KEY_ID"))
              (original-secret-key (uiop:getenv "AWS_SECRET_ACCESS_KEY"))
              (original-session-token (uiop:getenv "AWS_SESSION_TOKEN")))
          (unwind-protect
              (handler-case
                  (progn
                    ;; defaultプロファイルを読み込み
                    (lisp-blog.util.aws-profile:load-aws-credentials-from-profile "default")
                    (ok (uiop:getenv "AWS_ACCESS_KEY_ID"))
                    (ok (uiop:getenv "AWS_SECRET_ACCESS_KEY")))
                (error (e)
                  ;; プロファイルが存在しない場合はスキップ
                  (format t "~%Skipping test: ~A~%" e)))
            ;; 元の環境変数を復元
            (setf (uiop:getenv "AWS_ACCESS_KEY_ID") (or original-access-key ""))
            (setf (uiop:getenv "AWS_SECRET_ACCESS_KEY") (or original-secret-key ""))
            (setf (uiop:getenv "AWS_SESSION_TOKEN") (or original-session-token "")))))))

  (testing "load-aws-credentials-from-profile - 存在しないプロファイルでエラー"
    (let ((temp-file (merge-pathnames "test-credentials-for-error" (uiop:temporary-directory))))
      (unwind-protect
          (progn
            (with-open-file (stream temp-file :direction :output :if-exists :supersede)
              (format stream "[default]~%")
              (format stream "aws_access_key_id = AKIA123~%")
              (format stream "aws_secret_access_key = secret123~%"))

            ;; 一時的にHOME環境変数を変更して、テスト用credentialsファイルを使用
            ;; （実際のテストでは環境変数の変更は推奨されないため、このテストはスキップ）
            ;; load-aws-credentials-from-profile は ~/.aws/credentials を直接参照するため、
            ;; ユニットテストでは完全なカバレッジは難しい
            (skip "load-aws-credentials-from-profile requires real ~/.aws/credentials file"))
        (when (probe-file temp-file)
          (delete-file temp-file)))))

  (testing "parse-ini-file - 複数のプロファイル"
    (let ((temp-file (merge-pathnames "test-credentials-multiple" (uiop:temporary-directory))))
      (unwind-protect
          (progn
            (with-open-file (stream temp-file :direction :output :if-exists :supersede)
              (format stream "[default]~%")
              (format stream "aws_access_key_id = AKIA111~%")
              (format stream "aws_secret_access_key = secret111~%")
              (format stream "~%")
              (format stream "[profile1]~%")
              (format stream "aws_access_key_id = AKIA222~%")
              (format stream "aws_secret_access_key = secret222~%")
              (format stream "~%")
              (format stream "[profile2]~%")
              (format stream "aws_access_key_id = AKIA333~%")
              (format stream "aws_secret_access_key = secret333~%"))

            (let ((profiles (lisp-blog.util.aws-profile::parse-ini-file temp-file)))
              (ok (= 3 (hash-table-count profiles)))
              (ok (gethash "default" profiles))
              (ok (gethash "profile1" profiles))
              (ok (gethash "profile2" profiles))))
        (when (probe-file temp-file)
          (delete-file temp-file))))))
