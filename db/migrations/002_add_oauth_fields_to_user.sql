-- OAuth認証フィールドの追加
-- 作成日: 2025-10-26
-- 説明: userテーブルにemail, google_idカラムを追加（Google OAuth認証用）

-- emailカラムの追加（NULL許可）
ALTER TABLE "user"
ADD COLUMN IF NOT EXISTS email VARCHAR(255) NULL;

-- google_idカラムの追加（NULL許可）
ALTER TABLE "user"
ADD COLUMN IF NOT EXISTS google_id VARCHAR(255) NULL;

-- passwordカラムをNULL許可に変更（OAuth認証の場合はパスワード不要）
ALTER TABLE "user"
ALTER COLUMN password DROP NOT NULL;

-- インデックスの追加（検索パフォーマンス向上）
CREATE INDEX IF NOT EXISTS idx_user_email ON "user"(email);
CREATE INDEX IF NOT EXISTS idx_user_google_id ON "user"(google_id);

-- マイグレーション完了
SELECT 'Migration 002: OAuth fields added to user table' AS status;
