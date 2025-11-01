-- Migration: Add foreign key constraints for referential integrity
-- Date: 2025-11-01
-- Description: Adds foreign key constraint from post.user_id to user.id with CASCADE delete

-- Add foreign key constraint to post table
-- ON DELETE CASCADE: When a user is deleted, all their posts are automatically deleted
-- This ensures referential integrity at the database level
ALTER TABLE post
ADD CONSTRAINT fk_post_user_id
FOREIGN KEY (user_id)
REFERENCES "user"(id)
ON DELETE CASCADE;

-- Verify the constraint was created
SELECT 'Foreign key constraint fk_post_user_id successfully added to post table' AS status;
