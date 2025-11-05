-- Migration: Add user profile fields for settings page
-- Date: 2025-01-29
-- Description: Adds display_name, bio, avatar_url, SNS links, and updated_at to users table

-- Add profile fields to user table
ALTER TABLE "user"
ADD COLUMN IF NOT EXISTS display_name VARCHAR(100),
ADD COLUMN IF NOT EXISTS bio TEXT,
ADD COLUMN IF NOT EXISTS avatar_url VARCHAR(500),
ADD COLUMN IF NOT EXISTS twitter_url VARCHAR(500),
ADD COLUMN IF NOT EXISTS github_url VARCHAR(500),
ADD COLUMN IF NOT EXISTS website_url VARCHAR(500),
ADD COLUMN IF NOT EXISTS updated_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP;

-- Add constraint: bio must be 500 characters or less
DO $$
BEGIN
  IF NOT EXISTS (
    SELECT 1 FROM pg_constraint WHERE conname = 'check_bio_length'
  ) THEN
    ALTER TABLE "user" ADD CONSTRAINT check_bio_length CHECK (length(bio) <= 500);
  END IF;
END $$;

-- Add constraint: display_name must not be empty if set
DO $$
BEGIN
  IF NOT EXISTS (
    SELECT 1 FROM pg_constraint WHERE conname = 'check_display_name_not_empty'
  ) THEN
    ALTER TABLE "user" ADD CONSTRAINT check_display_name_not_empty CHECK (display_name IS NULL OR length(trim(display_name)) > 0);
  END IF;
END $$;

-- Create index on updated_at for sorting
CREATE INDEX IF NOT EXISTS idx_user_updated_at ON "user"(updated_at);

-- Add comment to table
COMMENT ON COLUMN "user".display_name IS 'User display name (defaults to username if NULL)';
COMMENT ON COLUMN "user".bio IS 'User biography (max 500 characters)';
COMMENT ON COLUMN "user".avatar_url IS 'URL to user avatar image stored in MinIO/S3';
COMMENT ON COLUMN "user".twitter_url IS 'User Twitter/X profile URL';
COMMENT ON COLUMN "user".github_url IS 'User GitHub profile URL';
COMMENT ON COLUMN "user".website_url IS 'User personal website URL';
COMMENT ON COLUMN "user".updated_at IS 'Timestamp of last profile update';
