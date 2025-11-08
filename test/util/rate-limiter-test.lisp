(in-package :lisp-blog-test)

;;; レート制限機能のテストスイート

;;; フィクスチャ

(defun with-test-redis (test-fn)
  "テスト用のRedis接続を確立してテストを実行"
  ;; グローバルRedis接続を使用するので、接続状態を確認するだけ
  (unless lisp-blog.util.rate-limiter:*rate-limiter-connection*
    (lisp-blog.util.rate-limiter:connect-rate-limiter))
  (funcall test-fn))

(defmacro with-redis-fixture (&body body)
  "Redis接続フィクスチャマクロ"
  `(with-test-redis (lambda () ,@body)))

(defun cleanup-test-keys ()
  "テスト用のキーをクリーンアップ"
  (with-redis-fixture
    (lisp-blog.util.rate-limiter:reset-rate-limit "test:user:1")
    (lisp-blog.util.rate-limiter:reset-rate-limit "test:user:2")
    (lisp-blog.util.rate-limiter:reset-rate-limit "test:ip:192.168.1.1")))

;;; 基本機能のテスト

(deftest rate-limiter-tests
  (testing "consume-tokens-basic"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:basic")
      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:basic" :limit 5 :window 10 :cost 1)
        (ok allowed "初回リクエスト成功")
        (ok (= 4 remaining) "残り4トークン"))

      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:basic" :limit 5 :window 10 :cost 1)
        (ok allowed "2回目リクエスト成功")
        (ok (= 3 remaining) "残り3トークン"))))

  (testing "consume-tokens-exhaustion"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:exhaust")
      (dotimes (i 5)
        (lisp-blog.util.rate-limiter:consume-tokens "test:exhaust" :limit 5 :window 10 :cost 1))

      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:exhaust" :limit 5 :window 10 :cost 1)
        (ok (not allowed) "6回目は失敗")
        (ok (= 0 remaining) "残り0トークン"))))

  (testing "consume-tokens-with-cost"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:cost")
      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:cost" :limit 10 :window 10 :cost 3)
        (ok allowed "コスト3リクエスト成功")
        (ok (= 7 remaining) "残り7トークン"))

      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:cost" :limit 10 :window 10 :cost 5)
        (ok allowed "コスト5リクエスト成功")
        (ok (= 2 remaining) "残り2トークン"))

      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:cost" :limit 10 :window 10 :cost 3)
        (ok (not allowed) "コスト3リクエスト失敗")
        (ok (= 2 remaining) "残り2トークン"))))

  ;;; check-rate-limit のテスト

  (testing "check-rate-limit-success"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:check:success")
      (handler-case
          (multiple-value-bind (allowed remaining reset)
              (lisp-blog.util.rate-limiter:check-rate-limit "test:check:success" :limit 3 :window 10)
            (ok allowed "レート制限内")
            (ok (= 2 remaining) "残り2トークン"))
        (lisp-blog.util.conditions:rate-limit-exceeded (e)
          (ok nil "rate-limit-exceededが発生すべきでない")))))

  (testing "check-rate-limit-exceeded"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:check:exceed")
      (dotimes (i 3)
        (lisp-blog.util.rate-limiter:check-rate-limit "test:check:exceed" :limit 3 :window 10))

      (ok (signals lisp-blog.util.conditions:rate-limit-exceeded
            (lisp-blog.util.rate-limiter:check-rate-limit "test:check:exceed" :limit 3 :window 10))
          "4回目はエラー発生")))

  (testing "check-rate-limit-error-details"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:check:details")
      (lisp-blog.util.rate-limiter:check-rate-limit "test:check:details" :limit 1 :window 10)

      (let ((error-caught nil))
        (handler-case
            (lisp-blog.util.rate-limiter:check-rate-limit "test:check:details" :limit 1 :window 10)
          (lisp-blog.util.conditions:rate-limit-exceeded (e)
            (setf error-caught t)
            (ok (= 1 (lisp-blog.util.conditions:rate-limit-exceeded-limit e))
                "limit が正しい")
            (ok (numberp (lisp-blog.util.conditions:rate-limit-exceeded-reset-time e))
                "reset-timeが数値")
            (ok (> (lisp-blog.util.conditions:rate-limit-exceeded-retry-after e) 0)
                "retry-afterが正の数")))
        (ok (not (null error-caught)) "rate-limit-exceededが発生"))))

  ;;; get-rate-limit-info のテスト

  (testing "get-rate-limit-info-fresh"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:info:fresh")
      (multiple-value-bind (remaining limit reset)
          (lisp-blog.util.rate-limiter:get-rate-limit-info "test:info:fresh" :limit 100 :window 60)
        (ok (= 100 remaining) "新規は満タン")
        (ok (= 100 limit) "limitが正しい")
        (ok (numberp reset) "resetが数値"))))

  (testing "get-rate-limit-info-after-consumption"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:info:consumed")
      (lisp-blog.util.rate-limiter:consume-tokens "test:info:consumed" :limit 50 :window 30 :cost 15)

      (multiple-value-bind (remaining limit reset)
          (lisp-blog.util.rate-limiter:get-rate-limit-info "test:info:consumed" :limit 50 :window 30)
        (ok (= 35 remaining) "消費後の残り")
        (ok (= 50 limit) "limitが正しい"))))

  ;;; 同時実行のテスト（簡易版）

  (testing "concurrent-token-consumption"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:concurrent")
      (let ((results nil))
        (dotimes (i 10)
          (multiple-value-bind (allowed remaining reset)
              (lisp-blog.util.rate-limiter:consume-tokens "test:concurrent" :limit 5 :window 10 :cost 1)
            (push allowed results)))

        (let ((success-count (count t (reverse results))))
          (ok (= 5 success-count) "最初の5回のみ成功")))))

  ;;; エッジケースのテスト

  (testing "zero-limit-always-fails"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:zero")
      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:zero" :limit 0 :window 10 :cost 1)
        (ok (not allowed) "制限値0では常に失敗")
        (ok (= 0 remaining) "残り0トークン"))))

  (testing "large-cost-immediate-exhaustion"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:large-cost")
      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:large-cost" :limit 10 :window 10 :cost 15)
        (ok (not allowed) "大きなコストで即座に失敗")
        (ok (= 10 remaining) "残り10トークン"))))

  (testing "different-windows-independent"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:window" :window 10)
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:window" :window 60)

      (lisp-blog.util.rate-limiter:consume-tokens "test:window" :limit 5 :window 10 :cost 3)

      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:window" :limit 10 :window 60 :cost 1)
        (ok allowed "異なるウィンドウは独立")
        (ok (= 9 remaining) "残り9トークン"))))

  ;;; トークン補充のテスト（簡易版）

  (testing "token-refill-simulation"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:refill")
      (lisp-blog.util.rate-limiter:consume-tokens "test:refill" :limit 10 :window 10 :cost 5 :refill-rate 10)

      (multiple-value-bind (allowed remaining reset)
          (lisp-blog.util.rate-limiter:consume-tokens "test:refill" :limit 10 :window 10 :cost 1 :refill-rate 10)
        (ok allowed "補充あり")
        (ok (<= 4 remaining 5) "残り4-5トークン"))))

  ;;; ユーティリティ関数のテスト

  (testing "make-rate-limit-key"
    (ok (string= "rate:user:123:60"
                 (lisp-blog.util.rate-limiter::make-rate-limit-key "user:123" 60))
        "キー生成が正しい")
    (ok (string= "rate:ip:192.168.1.1:300"
                 (lisp-blog.util.rate-limiter::make-rate-limit-key "ip:192.168.1.1" 300))
        "キー生成が正しい"))

  (testing "test-rate-limit-counter-accuracy-under-load"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:accuracy:1")
      (let* ((request-count 20)
             (limit 10)
             (success-count 0))
        (dotimes (i request-count)
          (handler-case
              (progn
                (lisp-blog.util.rate-limiter:check-rate-limit "test:accuracy:1"
                                :limit limit
                                :window 60)
                (incf success-count))
            (lisp-blog.util.conditions:rate-limit-exceeded () nil)))
        (ok (= success-count limit)
            (format nil "正確に~A個のリクエストが成功" limit)))))

  (testing "test-window-boundary-race-condition"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:boundary:1")
      (let ((results-before (make-array 5))
            (results-after (make-array 5)))
        (dotimes (i 5)
          (handler-case
              (progn
                (lisp-blog.util.rate-limiter:check-rate-limit "test:boundary:1" :limit 3 :window 1)
                (setf (aref results-before i) t))
            (lisp-blog.util.conditions:rate-limit-exceeded ()
              (setf (aref results-before i) nil))))
        (sleep 1.1)
        (dotimes (i 5)
          (handler-case
              (progn
                (lisp-blog.util.rate-limiter:check-rate-limit "test:boundary:1" :limit 3 :window 1)
                (setf (aref results-after i) t))
            (lisp-blog.util.conditions:rate-limit-exceeded ()
              (setf (aref results-after i) nil))))
        (ok (<= (count t results-before) 3) "最初のウィンドウで制限が適用")
        (ok (<= (count t results-after) 3) "リセット後のウィンドウで制限が適用"))))

  (testing "test-multiple-identifiers-isolation"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:isolated:user1")
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:isolated:user2")
      (let ((user1-success 0)
            (user2-success 0))
        (dotimes (i 5)
          (handler-case
              (progn
                (lisp-blog.util.rate-limiter:check-rate-limit "test:isolated:user1" :limit 3 :window 60)
                (incf user1-success))
            (lisp-blog.util.conditions:rate-limit-exceeded () nil)))
        (dotimes (i 5)
          (handler-case
              (progn
                (lisp-blog.util.rate-limiter:check-rate-limit "test:isolated:user2" :limit 3 :window 60)
                (incf user2-success))
            (lisp-blog.util.conditions:rate-limit-exceeded () nil)))
        (ok (= user1-success 3) "user1は3回まで成功")
        (ok (= user2-success 3) "user2も3回まで成功（独立）"))))

  (testing "test-distributed-rate-limiting"
    (with-redis-fixture
      (lisp-blog.util.rate-limiter:reset-rate-limit "test:distributed:1")
      (let ((client-results (make-array 3)))
        (dotimes (client 3)
          (let ((success 0))
            (dotimes (i 5)
              (handler-case
                  (progn
                    (lisp-blog.util.rate-limiter:check-rate-limit "test:distributed:1" :limit 10 :window 60)
                    (incf success))
                (lisp-blog.util.conditions:rate-limit-exceeded () nil)))
            (setf (aref client-results client) success)))
        (let ((total (reduce #'+ client-results)))
          (ok (<= total 10)
              (format nil "分散環境での合計: ~A/10" total)))))))

;;; クリーンアップは不要（Roveでは各testingが独立）
