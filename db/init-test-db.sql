-- テスト用データベース初期化スクリプト
-- このスクリプトはPostgreSQLコンテナ起動時に自動実行される
--
-- docker-compose.test.ymlのPostgreSQLサービスで使用
-- POSTGRES_DB, POSTGRES_USERは環境変数で設定済み

-- スキーマ権限の付与
GRANT ALL ON SCHEMA public TO lisp_blog_test_user;

-- 将来作成されるテーブルへの権限
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT ALL ON TABLES TO lisp_blog_test_user;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT ALL ON SEQUENCES TO lisp_blog_test_user;

-- UTF-8エンコーディングの確認
SHOW server_encoding;

-- 接続確認
SELECT 'Test database initialized successfully' AS status;
