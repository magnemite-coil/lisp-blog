#!/usr/bin/env sbcl --script
;;; カバレッジ測定スクリプト（全24スイート対応版）
;;;
;;; 使い方:
;;;   sbcl --script scripts/run-coverage.lisp
;;;
;;; 出力:
;;;   /tmp/coverage/cover-index.html - メインレポート
;;;   /tmp/coverage/*.html - 個別ファイルのカバレッジ詳細

(require :asdf)

;;; Quicklispのセットアップ
(let ((quicklisp-init (merge-pathnames "quicklisp/setup.lisp"
                                       (user-homedir-pathname))))
  (when (probe-file quicklisp-init)
    (load quicklisp-init)))

;;; sb-coverを有効化
(require :sb-cover)
(declaim (optimize sb-cover:store-coverage-data))

;;; カバレッジ出力ディレクトリの設定
(defparameter *coverage-dir* #P"/tmp/coverage/")

;;; 既存のカバレッジデータをクリア
(when (probe-file *coverage-dir*)
  (format t "~%🗑️  既存のカバレッジデータをクリア中...~%")
  (dolist (file (directory (merge-pathnames "*.dat" *coverage-dir*)))
    (delete-file file)))

(ensure-directories-exist *coverage-dir*)

;;; システムのロード（カバレッジ計測付き）
(format t "~%📦 システムをロード中（カバレッジ計測モード）...~%")
(handler-case
    (progn
      ;; テスト用システムをロード（src/とtest/の両方をカバー）
      (asdf:load-system :lisp-blog :force t)
      (asdf:load-system :lisp-blog-test :force t)
      (format t "✅ システムロード完了~%"))
  (error (e)
    (format t "❌ エラー: システムロードに失敗しました~%~A~%" e)
    (sb-ext:exit :code 1)))

;;; テストの実行
(format t "~%🧪 テスト実行中（全24スイート）...~%")
(format t "================================================~%~%")

(handler-case
    (progn
      ;; テスト環境のセットアップ
      (funcall (find-symbol "SETUP-TEST-ENVIRONMENT" :lisp-blog-test))

      ;; 全テスト実行（修正版 run-tests 関数を使用）
      (funcall (find-symbol "RUN-TESTS" :lisp-blog-test))

      ;; テスト環境のクリーンアップ
      (funcall (find-symbol "TEARDOWN-TEST-ENVIRONMENT" :lisp-blog-test))

      (format t "~%✅ テスト実行完了~%"))
  (error (e)
    (format t "~%⚠️  テスト実行中にエラーが発生しました: ~A~%" e)
    ;; テストエラーがあってもカバレッジレポートは生成する
    (format t "カバレッジレポート生成を続行します...~%")))

;;; カバレッジレポートの生成
(format t "~%================================================~%")
(format t "📊 カバレッジレポート生成中...~%~%")

(handler-case
    (progn
      (sb-cover:report *coverage-dir*)
      (format t "✅ レポート生成完了~%~%")
      (format t "📄 HTMLレポート: file://~A~%"
              (merge-pathnames "cover-index.html" *coverage-dir*))
      (format t "~%ブラウザで上記URLを開いてカバレッジ詳細を確認できます。~%"))
  (error (e)
    (format t "❌ エラー: レポート生成に失敗しました~%~A~%" e)
    (sb-ext:exit :code 1)))

;;; カバレッジ統計の出力
(format t "~%================================================~%")
(format t "📈 カバレッジ統計:~%~%")
(format t "詳細な統計情報はHTMLレポートを参照してください。~%")

(format t "~%================================================~%")
(format t "✅ カバレッジ測定完了~%~%")

;;; 正常終了
(sb-ext:exit :code 0)
