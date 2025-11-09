(in-package :lisp-blog-test)

;;; テストデータ生成ヘルパー

(defun create-test-posts (user-id count &key (published t))
  "指定数のテスト投稿を生成"
  (loop for i from 1 to count
        collect (lisp-blog.service.post:create-post
                 user-id
                 (format nil "Test Post ~A" i)
                 (format nil "Content for post ~A" i)
                 (if published "published" "draft"))))

(defun get-paginated-posts (&key (offset 0) (limit 10))
  "ページネーションパラメータ付きで投稿を取得"
  (mito:select-dao 'lisp-blog.model.post:post
    (sxql:order-by (:desc :created_at) (:desc :id))
    (sxql:limit limit)
    (sxql:offset offset)))

;;; Phase 3.1: ページネーション境界テスト

(deftest pagination-tests
  (testing "test-pagination-zero-offset: オフセット0での正常な動作を確認"
    (with-empty-db
      (let* ((user (create-test-user :username "pagetest"))
             (user-id (lisp-blog.model.user:user-id user)))
        ;; 15個の投稿を作成
        (create-test-posts user-id 15)
        ;; オフセット0で取得
        (let ((posts (get-paginated-posts :offset 0 :limit 10)))
          (ok (= 10 (length posts)) "最初の10件を取得")
          ;; 最新の投稿が最初に来ることを確認
          (ok (string= "Test Post 15"
                      (lisp-blog.model.post:post-title (first posts))))))))

  (testing "test-pagination-negative-offset-rejection: 負のオフセットが適切に処理される"
    (with-empty-db
      (let* ((user (create-test-user :username "negtest"))
             (user-id (lisp-blog.model.user:user-id user)))
        (create-test-posts user-id 5)
        ;; 負のオフセットでエラーまたは0として扱われる
        (handler-case
            (let ((posts (mito:select-dao 'lisp-blog.model.post:post
                           (sxql:offset -10)
                           (sxql:limit 10))))
              ;; エラーが発生しない場合、0として扱われる
              (ok (= 5 (length posts)) "負のオフセットは0として扱われる"))
          (error ()
            (ok t "負のオフセットでエラーが発生"))))))

  (testing "test-pagination-oversized-limit-capping: 過大なリミット値が適切に制限される"
    (with-empty-db
      (let* ((user (create-test-user :username "limitest"))
             (user-id (lisp-blog.model.user:user-id user)))
        (create-test-posts user-id 50)
        ;; 非常に大きなリミットを設定
        (let ((posts (get-paginated-posts :offset 0 :limit 10000)))
          ;; 実際のデータ数が返される
          (ok (= 50 (length posts)) "実際のデータ数が返される")))))

  (testing "test-pagination-last-page-partial-results: 最後のページで部分的な結果を正しく処理"
    (with-empty-db
      (let* ((user (create-test-user :username "lastpage"))
             (user-id (lisp-blog.model.user:user-id user)))
        ;; 25個の投稿（10件×2ページ + 5件）
        (create-test-posts user-id 25)
        ;; 3ページ目（部分的）
        (let ((posts (get-paginated-posts :offset 20 :limit 10)))
          (ok (= 5 (length posts)) "最後のページは5件のみ")))))

  (testing "test-pagination-empty-result-set: 空の結果セットの処理"
    (with-empty-db
      (let* ((user (create-test-user :username "emptytest"))
             (user-id (lisp-blog.model.user:user-id user)))
        ;; 投稿なし
        (let ((posts (get-paginated-posts :offset 0 :limit 10)))
          (ok (zerop (length posts)) "投稿がない場合は空のリスト"))
        ;; データはあるが範囲外
        (create-test-posts user-id 5)
        (let ((posts (get-paginated-posts :offset 100 :limit 10)))
          (ok (zerop (length posts)) "範囲外のオフセットで空のリスト")))))

  (testing "test-pagination-total-count-accuracy: 総件数カウントの正確性"
    (with-empty-db
      (let* ((user (create-test-user :username "counttest"))
             (user-id (lisp-blog.model.user:user-id user)))
        ;; 異なる公開状態の投稿を作成
        (create-test-posts user-id 10 :published t)
        (create-test-posts user-id 5 :published nil)
        ;; 全投稿数
        (let ((total (mito:count-dao 'lisp-blog.model.post:post)))
          (ok (= 15 total) "全投稿数は15"))
        ;; 公開投稿のみ
        (let ((published (mito:count-dao 'lisp-blog.model.post:post
                           :status "published")))
          (ok (= 10 published) "公開投稿は10件")))))

  (testing "test-pagination-sort-order-consistency: ソート順の一貫性を検証"
    (with-empty-db
      (let* ((user (create-test-user :username "sorttest"))
             (user-id (lisp-blog.model.user:user-id user)))
        ;; 時間差をつけて投稿を作成
        (dotimes (i 5)
          (lisp-blog.service.post:create-post
           user-id
           (format nil "Post ~A" i)
           "Content"
           "published")
          (sleep 0.1)) ; 作成時刻に十分な差をつける (100ms)
        ;; ページごとに取得
        (let ((page1 (get-paginated-posts :offset 0 :limit 3))
              (page2 (get-paginated-posts :offset 3 :limit 3)))
          ;; 新しい順で並んでいることを確認（created_at降順、同じ場合はid降順）
          (loop for i from 1 below (length page1)
                do (let ((prev-post (nth (1- i) page1))
                         (curr-post (nth i page1)))
                     (ok (or (local-time:timestamp>
                              (lisp-blog.model.post:post-created-at prev-post)
                              (lisp-blog.model.post:post-created-at curr-post))
                             (and (local-time:timestamp=
                                   (lisp-blog.model.post:post-created-at prev-post)
                                   (lisp-blog.model.post:post-created-at curr-post))
                                  (> (lisp-blog.model.post:post-id prev-post)
                                     (lisp-blog.model.post:post-id curr-post))))
                         "ページ内でソート順が保たれている (created_at DESC, id DESC)")))))))

  (testing "test-pagination-concurrent-data-changes: データ変更中のページネーション動作"
    (with-empty-db
      (let* ((user (create-test-user :username "concurtest"))
             (user-id (lisp-blog.model.user:user-id user))
             (initial-posts (create-test-posts user-id 10)))
        ;; 最初のページを取得
        (let ((page1 (get-paginated-posts :offset 0 :limit 5)))
          (ok (= 5 (length page1)))
          ;; データを追加
          (create-test-posts user-id 3)
          ;; 同じページを再取得
          (let ((page1-new (get-paginated-posts :offset 0 :limit 5)))
            ;; 新しい投稿が含まれる（最新順）
            (ok (not (equal (mapcar #'lisp-blog.model.post:post-id page1)
                           (mapcar #'lisp-blog.model.post:post-id page1-new)))
                "データ追加後、ページ内容が変わる"))))))

  (testing "test-pagination-deleted-items-handling: 削除されたアイテムの処理"
    (with-empty-db
      (let* ((user (create-test-user :username "deltest"))
             (user-id (lisp-blog.model.user:user-id user))
             (posts (create-test-posts user-id 10)))
        ;; 最初のページ
        (let ((page1 (get-paginated-posts :offset 0 :limit 5)))
          (ok (= 5 (length page1)))
          ;; いくつか削除
          (dotimes (i 3)
            (mito:delete-dao (nth i posts)))
          ;; 再取得
          (let ((page1-after (get-paginated-posts :offset 0 :limit 5)))
            (ok (= 5 (length page1-after)) "削除後も要求数を返す")
            ;; 削除されたIDが含まれないことを確認
            (let ((deleted-ids (mapcar #'lisp-blog.model.post:post-id
                                      (subseq posts 0 3)))
                  (current-ids (mapcar #'lisp-blog.model.post:post-id
                                     page1-after)))
              (dolist (deleted-id deleted-ids)
                (ok (not (member deleted-id current-ids))
                    "削除されたアイテムは含まれない"))))))))

  (testing "test-pagination-cursor-based-alternative: カーソルベースページネーションの代替実装テスト"
    (with-empty-db
      (let* ((user (create-test-user :username "cursortest"))
             (user-id (lisp-blog.model.user:user-id user))
             (posts (create-test-posts user-id 20)))
        ;; IDベースのカーソル実装
        (let* ((first-batch (mito:select-dao 'lisp-blog.model.post:post
                             (sxql:order-by (:desc :id))
                             (sxql:limit 5)))
               (last-id (lisp-blog.model.post:post-id (car (last first-batch))))
               ;; カーソル（最後のID）以降を取得
               (next-batch (mito:select-dao 'lisp-blog.model.post:post
                            (sxql:where (:< :id last-id))
                            (sxql:order-by (:desc :id))
                            (sxql:limit 5))))
          (ok (= 5 (length first-batch)) "最初のバッチは5件")
          (ok (= 5 (length next-batch)) "次のバッチも5件")
          ;; 重複がないことを確認
          (let ((first-ids (mapcar #'lisp-blog.model.post:post-id first-batch))
                (next-ids (mapcar #'lisp-blog.model.post:post-id next-batch)))
            (ok (null (intersection first-ids next-ids))
                "バッチ間で重複なし"))))))

  (testing "test-pagination-edge-combinations: 境界値の組み合わせパターン"
    (with-empty-db
      (let* ((user (create-test-user :username "edgetest"))
             (user-id (lisp-blog.model.user:user-id user)))
        (create-test-posts user-id 10)
        ;; 様々な境界値の組み合わせ
        (let ((test-cases '((0 0)      ; offset=0, limit=0
                           (0 1)      ; 最初の1件
                           (9 1)      ; 最後の1件
                           (10 10)    ; データ範囲外
                           (5 0)      ; limit=0
                           (0 1000)))) ; 過大なlimit
          (dolist (case test-cases)
            (destructuring-bind (offset limit) case
              (handler-case
                  (let ((posts (get-paginated-posts
                               :offset offset :limit limit)))
                    (cond
                      ((= limit 0)
                       (ok (null posts) "limit=0で空"))
                      ((>= offset 10)
                       (ok (null posts) "範囲外で空"))
                      (t
                       (ok (<= (length posts) limit)
                           (format nil "offset=~A, limit=~A で適切な件数"
                                  offset limit)))))
                (error ()
                  (ok t (format nil "offset=~A, limit=~A でエラー処理"
                              offset limit))))))))))

  (testing "test-pagination-performance-large-dataset: 大量データでのページネーション性能"
    (with-empty-db
      (let* ((user (create-test-user :username "perftest"))
             (user-id (lisp-blog.model.user:user-id user)))
        ;; 100件のデータを作成
        (create-test-posts user-id 100)
        ;; 各ページ取得の時間を測定
        (let ((timings '()))
          (dotimes (page 10)
            (let ((start (get-internal-real-time)))
              (get-paginated-posts :offset (* page 10) :limit 10)
              (push (- (get-internal-real-time) start) timings)))
          ;; 後半のページが著しく遅くないことを確認
          (let ((first-half (subseq timings 5))
                (second-half (subseq timings 0 5)))
            (ok (< (/ (float (reduce #'+ second-half))
                     (float (reduce #'+ first-half)))
                  2.0)
                "後半ページも2倍以内の時間で取得")))))))
