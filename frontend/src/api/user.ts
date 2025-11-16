import { apiClient } from './client';
import type {
  UserProfile,
  UpdateProfileRequest,
  ProfileResponse,
  UpdateProfileResponse,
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
