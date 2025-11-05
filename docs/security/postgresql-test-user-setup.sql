-- PostgreSQL Test User Security Setup
-- 目的: テストユーザーが本番DBに絶対にアクセスできないようにする
-- 実施日: 2025-11-05
-- 参照: docs/design/test-db-8-layer-defense.md (Phase 1)

-- ========================================
--  Step 1: PUBLIC role からの権限剥奪
-- ========================================

-- 本番データベース
REVOKE ALL ON DATABASE blogdb FROM PUBLIC;
REVOKE CONNECT ON DATABASE blogdb FROM PUBLIC;

-- システムデータベース
REVOKE ALL ON DATABASE postgres FROM PUBLIC;
REVOKE CONNECT ON DATABASE postgres FROM PUBLIC;

REVOKE ALL ON DATABASE template0 FROM PUBLIC;
REVOKE CONNECT ON DATABASE template0 FROM PUBLIC;

REVOKE ALL ON DATABASE template1 FROM PUBLIC;
REVOKE CONNECT ON DATABASE template1 FROM PUBLIC;

-- ========================================
--  Step 2: テストユーザーから明示的に剥奪
-- ========================================

REVOKE ALL PRIVILEGES ON DATABASE blogdb FROM lisp_blog_test_user;
REVOKE CONNECT ON DATABASE blogdb FROM lisp_blog_test_user;

REVOKE ALL PRIVILEGES ON DATABASE postgres FROM lisp_blog_test_user;
REVOKE CONNECT ON DATABASE postgres FROM lisp_blog_test_user;

REVOKE ALL PRIVILEGES ON DATABASE template0 FROM lisp_blog_test_user;
REVOKE CONNECT ON DATABASE template0 FROM lisp_blog_test_user;

REVOKE ALL PRIVILEGES ON DATABASE template1 FROM lisp_blog_test_user;
REVOKE CONNECT ON DATABASE template1 FROM lisp_blog_test_user;

-- ========================================
--  Step 3: テストDBへのアクセス許可
-- ========================================

GRANT ALL PRIVILEGES ON DATABASE lisp_blog_test TO lisp_blog_test_user;
GRANT CONNECT ON DATABASE lisp_blog_test TO lisp_blog_test_user;

-- ========================================
--  Step 4: 本番ユーザーの権限復元
-- ========================================

GRANT CONNECT ON DATABASE blogdb TO bloguser;
GRANT CONNECT ON DATABASE postgres TO "key-person";
GRANT CONNECT ON DATABASE template1 TO "key-person";

-- ========================================
--  検証クエリ
-- ========================================

-- テストユーザーの権限確認
SELECT datname,
       has_database_privilege('lisp_blog_test_user', datname, 'CONNECT') AS can_connect
FROM pg_database
WHERE datname IN ('blogdb', 'lisp_blog_test', 'postgres', 'template1', 'template0')
ORDER BY datname;

-- 期待される結果:
-- blogdb         | f  (拒否)
-- lisp_blog_test | t  (許可)
-- postgres       | f  (拒否)
-- template0      | f  (拒否)
-- template1      | f  (拒否)
