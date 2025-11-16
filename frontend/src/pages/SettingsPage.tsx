import { useState, useEffect } from 'react';
import { useNavigate } from 'react-router-dom';
import { useAuth } from '../hooks/useAuth';
import { useToast } from '../contexts/ToastContext';
import { Header } from '../components/Header/Header';
import { ProfileSection } from '../components/Settings/ProfileSection';
import * as userApi from '../api/user';
import type { UserProfile, UpdateProfileRequest } from '../types/User';
import styles from './SettingsPage.module.css';

/**
 * 設定ページ
 *
 * ユーザーがプロフィール情報を編集できるページです。
 * フェーズ1: プロフィール基本機能（表示名、自己紹介、SNSリンク）
 */
export function SettingsPage() {
  const { isAuthenticated, isLoading: authLoading } = useAuth();
  const navigate = useNavigate();
  const { showSuccess, showError } = useToast();

  const [profile, setProfile] = useState<UserProfile | null>(null);
  const [isLoading, setIsLoading] = useState(true);
  const [isSaving, setIsSaving] = useState(false);
  const [error, setError] = useState<string>('');

  /**
   * 未ログインの場合はログインページへリダイレクト
   */
  useEffect(() => {
    if (!authLoading && !isAuthenticated) {
      navigate('/login');
    }
  }, [authLoading, isAuthenticated, navigate]);

  /**
   * プロフィール情報を取得
   */
  useEffect(() => {
    if (isAuthenticated) {
      fetchProfile();
    }
  }, [isAuthenticated]);

  const fetchProfile = async () => {
    try {
      setError('');
      setIsLoading(true);
      const data = await userApi.getProfile();
      setProfile(data);
    } catch (err: any) {
      console.error('プロフィールの取得に失敗:', err);
      setError('プロフィールの取得に失敗しました。');
      showError('プロフィールの取得に失敗しました');
    } finally {
      setIsLoading(false);
    }
  };

  /**
   * プロフィール更新処理
   */
  const handleSave = async (data: UpdateProfileRequest) => {
    try {
      setIsSaving(true);
      setError('');
      const updatedProfile = await userApi.updateProfile(data);
      setProfile(updatedProfile);
      showSuccess('プロフィールを更新しました');
    } catch (err: any) {
      console.error('プロフィールの更新に失敗:', err);
      const errorMessage = err.message || 'プロフィールの更新に失敗しました';
      setError(errorMessage);
      showError(errorMessage);
      throw err; // Re-throw to let ProfileSection handle it
    } finally {
      setIsSaving(false);
    }
  };

  if (authLoading || isLoading) {
    return (
      <div className={styles.container}>
        <Header />
        <main className={styles.main}>
          <div className={styles.content}>
            <div className={styles.loading}>読み込み中...</div>
          </div>
        </main>
      </div>
    );
  }

  return (
    <div className={styles.container}>
      <Header />

      <main className={styles.main}>
        <div className={styles.content}>
          <h1 className={styles.pageTitle}>設定</h1>

          {error && (
            <div className={styles.error}>
              <p className={styles.errorText}>{error}</p>
            </div>
          )}

          {profile && (
            <ProfileSection
              profile={profile}
              onSave={handleSave}
              isSaving={isSaving}
            />
          )}
        </div>
      </main>
    </div>
  );
}
