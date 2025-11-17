import { apiClient } from './client';
import type {
  UserProfile,
  UpdateProfileRequest,
  ProfileResponse,
  UpdateProfileResponse,
  UploadAvatarResponse,
  DeleteAvatarResponse,
} from '../types/User';

/**
 * ユーザープロフィールAPI関数
 *
 * バックエンドの /api/user/* エンドポイントと通信します。
 */

/**
 * 現在のユーザーのプロフィールを取得
 *
 * @returns ユーザープロフィール情報
 */
export async function getProfile(): Promise<UserProfile> {
  const response = await apiClient.get<ProfileResponse>('/api/user/profile');
  return response.data.data;
}

/**
 * ユーザープロフィールを更新
 *
 * @param data - 更新するフィールド
 * @returns 更新後のユーザープロフィール情報
 */
export async function updateProfile(data: UpdateProfileRequest): Promise<UserProfile> {
  const response = await apiClient.put<UpdateProfileResponse>('/api/user/profile', data);
  return response.data.data;
}

/**
 * アバター画像をアップロード
 *
 * @param file - アップロードするファイル（JPEG/PNG、最大5MB）
 * @returns アップロード後の署名付きURL（15分間有効）
 */
export async function uploadAvatar(file: File): Promise<string> {
  const formData = new FormData();
  formData.append('avatar', file);

  const response = await apiClient.post<UploadAvatarResponse>('/api/user/avatar', formData, {
    headers: {
      'Content-Type': 'multipart/form-data',
    },
  });
  return response.data.data.avatar_url;
}

/**
 * アバター画像を削除
 *
 * @returns 削除成功メッセージ
 */
export async function deleteAvatar(): Promise<string> {
  const response = await apiClient.delete<DeleteAvatarResponse>('/api/user/avatar');
  return response.data.data.message;
}
