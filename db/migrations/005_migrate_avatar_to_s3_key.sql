-- Migration: Migrate avatar_url to avatar_s3_key (v2.0)
-- Date: 2025-01-14
-- Description: Replace avatar_url with avatar_s3_key + avatar_updated_at for presigned URL support
-- BREAKING CHANGE: Existing avatar_url data will be lost

-- ステップ1: 既存のavatar_urlカラムを削除（開発データのみ、削除OK）
ALTER TABLE "user" DROP COLUMN IF EXISTS avatar_url;

-- ステップ2: 新規カラム追加
ALTER TABLE "user"
ADD COLUMN avatar_s3_key VARCHAR(500),
ADD COLUMN avatar_updated_at TIMESTAMP;

-- ステップ3: インデックス作成（パフォーマンス最適化）
CREATE INDEX IF NOT EXISTS idx_user_avatar_s3_key
ON "user"(avatar_s3_key)
WHERE avatar_s3_key IS NOT NULL;

CREATE INDEX IF NOT EXISTS idx_user_avatar_updated_at
ON "user"(avatar_updated_at)
WHERE avatar_updated_at IS NOT NULL;

-- ステップ4: コメント追加（ドキュメント化）
COMMENT ON COLUMN "user".avatar_s3_key IS 'Avatar image S3 object key (path only, not URL). Example: avatar/123/2025-01-30-a3f9e2b17c4d8e5f6a1b2c3d4e5f6a7b.jpg';
COMMENT ON COLUMN "user".avatar_updated_at IS 'Timestamp of last avatar update (used for cache invalidation)';

-- ステップ5: 検証クエリ（マイグレーション成功確認）
SELECT 'Migration 005 completed: avatar_url -> avatar_s3_key + avatar_updated_at' AS status;
