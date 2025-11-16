import { useState, useEffect } from 'react';
import type { UserProfile, UpdateProfileRequest } from '../../types/User';
import styles from './ProfileSection.module.css';

interface ProfileSectionProps {
  profile: UserProfile;
  onSave: (data: UpdateProfileRequest) => Promise<void>;
  isSaving: boolean;
}

/**
 * プロフィール設定セクション
 *
 * 表示名、自己紹介、SNSリンクを編集できるフォーム。
 * バリデーション: 表示名100文字、自己紹介500文字、URLはHTTPSのみ。
 */
export function ProfileSection({ profile, onSave, isSaving }: ProfileSectionProps) {
  const [displayName, setDisplayName] = useState(profile.display_name || '');
  const [bio, setBio] = useState(profile.bio || '');
  const [twitterUrl, setTwitterUrl] = useState(profile.twitter_url || '');
  const [githubUrl, setGithubUrl] = useState(profile.github_url || '');
  const [websiteUrl, setWebsiteUrl] = useState(profile.website_url || '');
  const [errors, setErrors] = useState<Record<string, string>>({});

  // プロフィールが変更されたらフォームを更新
  useEffect(() => {
    setDisplayName(profile.display_name || '');
    setBio(profile.bio || '');
    setTwitterUrl(profile.twitter_url || '');
    setGithubUrl(profile.github_url || '');
    setWebsiteUrl(profile.website_url || '');
  }, [profile]);

  /**
   * HTTPSのURLかどうかを検証
   */
  const isValidHttpsUrl = (url: string): boolean => {
    if (!url) return true; // 空の場合はOK
    const pattern = /^https:\/\/[a-zA-Z0-9.-]+\.[a-zA-Z]{2,}(\/.*)?$/;
    return pattern.test(url);
  };

  /**
   * フォームバリデーション
   */
  const validateForm = (): boolean => {
    const newErrors: Record<string, string> = {};

    // 表示名のバリデーション
    if (displayName && displayName.trim().length === 0) {
      newErrors.displayName = '表示名を空にすることはできません';
    }
    if (displayName && displayName.length > 100) {
      newErrors.displayName = '表示名は100文字以内で入力してください';
    }

    // 自己紹介のバリデーション
    if (bio && bio.length > 500) {
      newErrors.bio = '自己紹介は500文字以内で入力してください';
    }

    // URLのバリデーション（HTTPSのみ）
    if (twitterUrl && !isValidHttpsUrl(twitterUrl)) {
      newErrors.twitterUrl = 'Twitter URLはHTTPS形式で入力してください';
    }
    if (githubUrl && !isValidHttpsUrl(githubUrl)) {
      newErrors.githubUrl = 'GitHub URLはHTTPS形式で入力してください';
    }
    if (websiteUrl && !isValidHttpsUrl(websiteUrl)) {
      newErrors.websiteUrl = 'WebサイトURLはHTTPS形式で入力してください';
    }

    setErrors(newErrors);
    return Object.keys(newErrors).length === 0;
  };

  /**
   * フォーム送信処理
   */
  const handleSubmit = async (e: React.FormEvent) => {
    e.preventDefault();

    if (!validateForm()) {
      return;
    }

    const data: UpdateProfileRequest = {
      display_name: displayName || undefined,
      bio: bio || undefined,
      twitter_url: twitterUrl || undefined,
      github_url: githubUrl || undefined,
      website_url: websiteUrl || undefined,
    };

    try {
      await onSave(data);
    } catch (err: any) {
      // エラーはonSaveで処理される
      if (err.field) {
        setErrors({ [err.field]: err.message });
      }
    }
  };

  return (
    <section className={styles.section}>
      <h2 className={styles.sectionTitle}>プロフィール設定</h2>

      <form onSubmit={handleSubmit} className={styles.form}>
        {/* 表示名 */}
        <div className={styles.formGroup}>
          <label htmlFor="displayName" className={styles.label}>
            表示名
          </label>
          <input
            id="displayName"
            type="text"
            value={displayName}
            onChange={(e) => setDisplayName(e.target.value)}
            className={`${styles.input} ${errors.displayName ? styles.inputError : ''}`}
            placeholder={profile.username}
            maxLength={100}
          />
          {errors.displayName && (
            <p className={styles.errorText}>{errors.displayName}</p>
          )}
          <p className={styles.helpText}>
            空の場合はユーザー名が使用されます
          </p>
        </div>

        {/* 自己紹介 */}
        <div className={styles.formGroup}>
          <label htmlFor="bio" className={styles.label}>
            自己紹介
          </label>
          <textarea
            id="bio"
            value={bio}
            onChange={(e) => setBio(e.target.value)}
            className={`${styles.textarea} ${errors.bio ? styles.inputError : ''}`}
            placeholder="自己紹介を入力してください"
            rows={5}
            maxLength={500}
          />
          <div className={styles.charCount}>
            {bio.length}/500
          </div>
          {errors.bio && (
            <p className={styles.errorText}>{errors.bio}</p>
          )}
        </div>

        {/* SNSリンク */}
        <div className={styles.snsSection}>
          <h3 className={styles.subsectionTitle}>SNSリンク</h3>

          {/* Twitter URL */}
          <div className={styles.formGroup}>
            <label htmlFor="twitterUrl" className={styles.label}>
              Twitter
            </label>
            <input
              id="twitterUrl"
              type="url"
              value={twitterUrl}
              onChange={(e) => setTwitterUrl(e.target.value)}
              className={`${styles.input} ${errors.twitterUrl ? styles.inputError : ''}`}
              placeholder="https://twitter.com/username"
            />
            {errors.twitterUrl && (
              <p className={styles.errorText}>{errors.twitterUrl}</p>
            )}
          </div>

          {/* GitHub URL */}
          <div className={styles.formGroup}>
            <label htmlFor="githubUrl" className={styles.label}>
              GitHub
            </label>
            <input
              id="githubUrl"
              type="url"
              value={githubUrl}
              onChange={(e) => setGithubUrl(e.target.value)}
              className={`${styles.input} ${errors.githubUrl ? styles.inputError : ''}`}
              placeholder="https://github.com/username"
            />
            {errors.githubUrl && (
              <p className={styles.errorText}>{errors.githubUrl}</p>
            )}
          </div>

          {/* Website URL */}
          <div className={styles.formGroup}>
            <label htmlFor="websiteUrl" className={styles.label}>
              Webサイト
            </label>
            <input
              id="websiteUrl"
              type="url"
              value={websiteUrl}
              onChange={(e) => setWebsiteUrl(e.target.value)}
              className={`${styles.input} ${errors.websiteUrl ? styles.inputError : ''}`}
              placeholder="https://example.com"
            />
            {errors.websiteUrl && (
              <p className={styles.errorText}>{errors.websiteUrl}</p>
            )}
          </div>
        </div>

        {/* 保存ボタン */}
        <div className={styles.actions}>
          <button
            type="submit"
            className={styles.saveButton}
            disabled={isSaving}
          >
            {isSaving ? '保存中...' : '保存'}
          </button>
        </div>
      </form>
    </section>
  );
}
