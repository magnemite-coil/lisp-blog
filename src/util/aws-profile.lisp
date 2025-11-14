(in-package :cl-user)
(defpackage lisp-blog.util.aws-profile
  (:use :cl)
  (:import-from :cl-ppcre
                :scan
                :regex-replace-all)
  (:export :load-aws-credentials-from-profile))
(in-package :lisp-blog.util.aws-profile)

(defun parse-ini-file (file-path)
  "INIファイルをパースしてハッシュテーブルを返す

   引数:
     file-path - INIファイルのパス（例: ~/.aws/credentials）

   戻り値:
     ハッシュテーブル（キー: プロファイル名、値: プロファイル設定のハッシュテーブル）

   例:
     {
       'default' => {'aws_access_key_id' => 'AKIA...', 'aws_secret_access_key' => '...'},
       'lisp-blog' => {'aws_access_key_id' => 'AKIA...', 'aws_secret_access_key' => '...'}
     }"
  (let ((profiles (make-hash-table :test 'equal))
        (current-profile nil))
    (when (probe-file file-path)
      (with-open-file (stream file-path :direction :input)
        (loop for line = (read-line stream nil nil)
              while line
              do (let ((trimmed (string-trim '(#\Space #\Tab) line)))
                   (cond
                     ;; プロファイルセクション: [profile-name]
                     ((and (> (length trimmed) 2)
                           (char= (char trimmed 0) #\[)
                           (char= (char trimmed (1- (length trimmed))) #\]))
                      (setf current-profile
                            (string-trim '(#\Space #\Tab)
                                       (subseq trimmed 1 (1- (length trimmed)))))
                      (setf (gethash current-profile profiles)
                            (make-hash-table :test 'equal)))

                     ;; キー=値のペア
                     ((and current-profile
                           (not (string= trimmed ""))
                           (not (char= (char trimmed 0) #\#))
                           (not (char= (char trimmed 0) #\;)))
                      (let ((equal-pos (position #\= trimmed)))
                        (when equal-pos
                          (let ((key (string-trim '(#\Space #\Tab)
                                                 (subseq trimmed 0 equal-pos)))
                                (value (string-trim '(#\Space #\Tab)
                                                   (subseq trimmed (1+ equal-pos)))))
                            (setf (gethash key (gethash current-profile profiles))
                                  value))))))))))
    profiles))

(defun load-aws-credentials-from-profile (&optional (profile-name (or (uiop:getenv "AWS_PROFILE") "default")))
  "AWSプロファイルから認証情報を読み込んで環境変数に設定

   引数:
     profile-name - AWSプロファイル名（デフォルト: 環境変数AWS_PROFILE、未設定時は'default'）

   副作用:
     以下の環境変数を設定:
     - AWS_ACCESS_KEY_ID
     - AWS_SECRET_ACCESS_KEY
     - AWS_SESSION_TOKEN (存在する場合)

   エラー:
     - ~/.aws/credentialsファイルが存在しない場合はエラー
     - 指定されたプロファイルが存在しない場合はエラー

   使用方法:
     ;; デフォルトプロファイル
     (load-aws-credentials-from-profile)

     ;; 特定のプロファイル
     (load-aws-credentials-from-profile \"lisp-blog\")

   セキュリティ:
     - 認証情報は環境変数にのみ保存（ログに出力しない）
     - ~/.aws/credentialsファイルの権限は600推奨"
  (let* ((home-dir (uiop:getenv "HOME"))
         (credentials-path (merge-pathnames ".aws/credentials" home-dir))
         (config-path (merge-pathnames ".aws/config" home-dir)))

    ;; ~/.aws/credentials ファイルの存在確認
    (unless (probe-file credentials-path)
      (error "AWS credentials file not found: ~A~%Please run 'aws configure' or create ~~/.aws/credentials manually."
             credentials-path))

    ;; credentialsファイルのパース
    (let ((profiles (parse-ini-file credentials-path)))
      (unless (gethash profile-name profiles)
        (error "AWS profile '~A' not found in ~A~%Available profiles: ~{~A~^, ~}"
               profile-name
               credentials-path
               (loop for key being the hash-keys of profiles collect key)))

      (let ((profile (gethash profile-name profiles)))
        ;; 環境変数に設定
        (let ((access-key (gethash "aws_access_key_id" profile))
              (secret-key (gethash "aws_secret_access_key" profile))
              (session-token (gethash "aws_session_token" profile)))

          (unless (and access-key secret-key)
            (error "AWS credentials incomplete in profile '~A'. Both aws_access_key_id and aws_secret_access_key are required."
                   profile-name))

          ;; 環境変数に設定
          (setf (uiop:getenv "AWS_ACCESS_KEY_ID") access-key)
          (setf (uiop:getenv "AWS_SECRET_ACCESS_KEY") secret-key)
          (when session-token
            (setf (uiop:getenv "AWS_SESSION_TOKEN") session-token))

          ;; 成功メッセージ（認証情報は表示しない）
          (format t "AWS credentials loaded from profile: ~A~%" profile-name)
          t)))))
