/**
 * ユーザー情報の型定義
 * バックエンドの users テーブルに対応
 */
export interface User {
  id: number;
  username: string;
  created_at: string; // ISO 8601 形式の日時文字列
}

/**
 * ログインリクエストの型
 */
export interface LoginRequest {
  username: string;
  password: string;
}

/**
 * ユーザー登録リクエストの型
 */
export interface RegisterRequest {
  username: string;
  password: string;
}

/**
 * ログインレスポンスの型
 * バックエンドは {success: true, data: {...}} 形式で返す
 */
export interface LoginResponse {
  success: boolean;
  data: User;
  message?: string;
  error?: string;
}

/**
 * ユーザープロフィール情報の型
 * GET /api/user/profile のレスポンス
 */
export interface UserProfile {
  id: number;
  username: string;
  display_name: string | null;
  bio: string | null;
  avatar_url: string | null;
  twitter_url: string | null;
  github_url: string | null;
  website_url: string | null;
  created_at: string;
  updated_at: string;
  avatar_updated_at: string | null;
}

/**
 * プロフィール更新リクエストの型
 * PUT /api/user/profile
 */
export interface UpdateProfileRequest {
  display_name?: string;
  bio?: string;
  twitter_url?: string;
  github_url?: string;
  website_url?: string;
}

/**
 * プロフィール取得レスポンスの型
 */
export interface ProfileResponse {
  success: boolean;
  data: UserProfile;
}

/**
 * プロフィール更新レスポンスの型
 */
export interface UpdateProfileResponse {
  success: boolean;
  data: UserProfile;
}

/**
 * アバターアップロードレスポンスの型
 * POST /api/user/avatar
 */
export interface UploadAvatarResponse {
  success: boolean;
  data: {
    avatar_url: string;
    message: string;
  };
}

/**
 * アバター削除レスポンスの型
 * DELETE /api/user/avatar
 */
export interface DeleteAvatarResponse {
  success: boolean;
  data: {
    message: string;
  };
}
