(in-package :cl-user)
(defpackage lisp-blog.util.auth
  (:use :cl)
  (:import-from :lisp-blog.util.conditions
                :authentication-error
                :authorization-error)
  (:export :require-authentication
           :get-authenticated-user
           :require-resource-ownership
           :check-resource-ownership
           :with-authentication-check
           ;; 特殊変数
           :*auth-request*
           :*authenticated-user*))
(in-package :lisp-blog.util.auth)

;;; 特殊変数

(defvar *auth-request* nil
  "現在のHTTPリクエストオブジェクト。
   Caveman2のハンドラー内で自動的にバインドされる。")

;;; 内部ヘルパー関数

(defun get-session-id-from-request ()
  "現在のリクエストからセッションIDを取得する。

   戻り値: セッションID文字列または nil"
  (when *auth-request*
    (let* ((request-cookies-fn (find-symbol "REQUEST-COOKIES" "LACK.REQUEST"))
           (cookies (when request-cookies-fn
                      (funcall request-cookies-fn *auth-request*))))
      (cdr (assoc "session_id" cookies :test #'string=)))))

;;; 認証関数

(defun require-authentication ()
  "現在のリクエストで認証されているユーザーを取得する。
   認証されていない場合は authentication-error をシグナルする。

   戻り値: userオブジェクト

   例外:
   - authentication-error: 認証されていない場合

   使用例:
   (handler-case
       (let ((user (require-authentication)))
         ;; 認証済みユーザーで処理を実行
         (format t \"User is authenticated\"))
     (authentication-error (e)
       ;; エラーハンドリング
       (format t \"Authentication failed\")))"
  (let* ((session-id (get-session-id-from-request))
         (get-user-by-session-fn (find-symbol "GET-USER-BY-SESSION" "LISP-BLOG.SERVICE.AUTH"))
         (user (when (and session-id get-user-by-session-fn)
                 (funcall get-user-by-session-fn session-id))))
    (unless user
      (error 'authentication-error
             :message "Authentication required"
             :code :auth-required))
    user))

(defun get-authenticated-user ()
  "現在のリクエストで認証されているユーザーを取得する。
   認証されていない場合は nil を返す。

   戻り値: userオブジェクトまたは nil

   使用例:
   (let ((user (get-authenticated-user)))
     (if user
         (format t \"User is authenticated\")
         (format t \"Not authenticated\")))"
  (let* ((session-id (get-session-id-from-request))
         (get-user-by-session-fn (find-symbol "GET-USER-BY-SESSION" "LISP-BLOG.SERVICE.AUTH")))
    (when (and session-id get-user-by-session-fn)
      (funcall get-user-by-session-fn session-id))))

;;; 認可関数

(defun require-resource-ownership (user resource &key (resource-type "resource") (owner-id-fn nil))
  "ユーザーがリソースの所有者であることを確認する。
   所有者でない場合は authorization-error をシグナルする。

   引数:
   - user: userオブジェクト
   - resource: リソースオブジェクト
   - resource-type: リソースタイプ名（エラーメッセージ用）
   - owner-id-fn: リソースから所有者IDを取得する関数（省略時は標準的な名前を試す）

   例外:
   - authorization-error: 所有者でない場合

   使用例:
   (let* ((user (require-authentication))
          (post (get-post-by-id id)))
     (require-resource-ownership user post :resource-type \"post\")
     ;; 権限確認済み、処理を続行
     (update-post post ...))"
  (unless user
    (error 'authentication-error
           :message "Authentication required"
           :code :auth-required))

  (unless resource
    (error "Resource cannot be nil"))

  (let* ((user-id-fn (find-symbol "USER-ID" "LISP-BLOG.MODEL.USER"))
         (user-id-value (when user-id-fn (funcall user-id-fn user)))
         (resource-owner-id
          (if owner-id-fn
              (funcall owner-id-fn resource)
              ;; 標準的なアクセサ名を試す
              (let ((post-user-id-fn (find-symbol "POST-USER-ID" "LISP-BLOG.MODEL.POST")))
                (cond
                  ((and post-user-id-fn (fboundp post-user-id-fn))
                   (funcall post-user-id-fn resource))
                  ((slot-exists-p resource 'user-id)
                   (slot-value resource 'user-id))
                  (t
                   (error "Cannot determine resource owner ID")))))))
    (unless (= user-id-value resource-owner-id)
      (error 'authorization-error
             :message (format nil "You don't have permission to access this ~A" resource-type)
             :code :permission-denied))))

(defun check-resource-ownership (user resource &key (owner-id-fn nil))
  "ユーザーがリソースの所有者かどうかをチェックする。

   引数:
   - user: userオブジェクト
   - resource: リソースオブジェクト
   - owner-id-fn: リソースから所有者IDを取得する関数（省略時は標準的な名前を試す）

   戻り値: t（所有者の場合）または nil（所有者でない場合）

   使用例:
   (when (check-resource-ownership user post)
     ;; 所有者の場合の処理
     (format t \"User owns this post\"))"
  (and user
       resource
       (let* ((user-id-fn (find-symbol "USER-ID" "LISP-BLOG.MODEL.USER"))
              (user-id-value (when user-id-fn (funcall user-id-fn user)))
              (resource-owner-id
               (if owner-id-fn
                   (funcall owner-id-fn resource)
                   ;; 標準的なアクセサ名を試す
                   (let ((post-user-id-fn (find-symbol "POST-USER-ID" "LISP-BLOG.MODEL.POST")))
                     (cond
                       ((and post-user-id-fn (fboundp post-user-id-fn))
                        (funcall post-user-id-fn resource))
                       ((slot-exists-p resource 'user-id)
                        (slot-value resource 'user-id))
                       (t nil))))))
         (and user-id-value
              resource-owner-id
              (= user-id-value resource-owner-id)))))

;;; 便利マクロ

(defmacro with-authentication-check (&body body)
  "認証チェックを行い、認証済みユーザーをスコープに導入する。
   認証に失敗した場合は authentication-error をシグナルする。

   使用例:
   (with-authentication-check
     ;; *authenticated-user* が利用可能
     (format t \"Authenticated as: ~A\" (user-username *authenticated-user*))
     (create-post (user-id *authenticated-user*) title content))"
  `(let ((*authenticated-user* (require-authentication)))
     ,@body))

(defvar *authenticated-user* nil
  "with-authentication-check マクロ内で利用可能な認証済みユーザー。")