import { useState, useEffect, useRef } from 'react';
import type { UserProfile, UpdateProfileRequest } from '../../types/User';
import styles from './ProfileSection.module.css';

interface ProfileSectionProps {
  profile: UserProfile;
  onSave: (data: UpdateProfileRequest) => Promise<void>;
  isSaving: boolean;
  onAvatarUpload: (file: File) => Promise<void>;
  onAvatarDelete: () => Promise<void>;
  isUploadingAvatar: boolean;
}

// アバターの最大サイズ（5MB）
const MAX_AVATAR_SIZE = 5 * 1024 * 1024;
// 許可される画像タイプ
const ALLOWED_IMAGE_TYPES = ['image/jpeg', 'image/png'];

/**
 * プロフィール設定セクション
 *
 * 表示名、自己紹介、SNSリンクを編集できるフォーム。
 * バリデーション: 表示名100文字、自己紹介500文字、URLはHTTPSのみ。
 */
export function ProfileSection({
  profile,
  onSave,
  isSaving,
  onAvatarUpload,
  onAvatarDelete,
  isUploadingAvatar,
}: ProfileSectionProps) {
  const [displayName, setDisplayName] = useState(profile.display_name || '');
  const [bio, setBio] = useState(profile.bio || '');
  const [twitterUrl, setTwitterUrl] = useState(profile.twitter_url || '');
  const [githubUrl, setGithubUrl] = useState(profile.github_url || '');
  const [websiteUrl, setWebsiteUrl] = useState(profile.website_url || '');
  const [errors, setErrors] = useState<Record<string, string>>({});

  // アバター関連の状態
  const [avatarPreview, setAvatarPreview] = useState<string | null>(profile.avatar_url);
  const [selectedFile, setSelectedFile] = useState<File | null>(null);
  const fileInputRef = useRef<HTMLInputElement>(null);

  // プロフィールが変更されたらフォームを更新
  useEffect(() => {
    setDisplayName(profile.display_name || '');
    setBio(profile.bio || '');
    setTwitterUrl(profile.twitter_url || '');
    setGithubUrl(profile.github_url || '');
    setWebsiteUrl(profile.website_url || '');
    setAvatarPreview(profile.avatar_url);
    setSelectedFile(null);
  }, [profile]);

  /**
   * ファイル選択ダイアログを開く
   */
  const handleAvatarClick = () => {
    fileInputRef.current?.click();
  };

  /**
   * ファイル選択時の処理
   */
  const handleFileChange = (e: React.ChangeEvent<HTMLInputElement>) => {
    const file = e.target.files?.[0];
    if (!file) return;

    // ファイルタイプチェック
    if (!ALLOWED_IMAGE_TYPES.includes(file.type)) {
      setErrors((prev) => ({
        ...prev,
        avatar: 'JPEGまたはPNG形式の画像を選択してください',
      }));
      return;
    }

    // ファイルサイズチェック
    if (file.size > MAX_AVATAR_SIZE) {
      setErrors((prev) => ({
        ...prev,
        avatar: '画像サイズは5MB以下にしてください',
      }));
      return;
    }

    // エラーをクリア
    setErrors((prev) => {
      const newErrors = { ...prev };
      delete newErrors.avatar;
      return newErrors;
    });

    // プレビュー表示
    const reader = new FileReader();
    reader.onload = (event) => {
      setAvatarPreview(event.target?.result as string);
    };
    reader.readAsDataURL(file);

    setSelectedFile(file);
  };

  /**
   * アバターアップロード処理
   */
  const handleAvatarUploadClick = async () => {
    if (!selectedFile) return;

    try {
      await onAvatarUpload(selectedFile);
      setSelectedFile(null);
      // エラーをクリア
      setErrors((prev) => {
        const newErrors = { ...prev };
        delete newErrors.avatar;
        return newErrors;
      });
    } catch {
      // エラーはSettingsPageで処理される
    }
  };

  /**
   * アバター削除処理
   */
  const handleAvatarDeleteClick = async () => {
    if (!confirm('アバターを削除しますか？')) return;

    try {
      await onAvatarDelete();
      setAvatarPreview(null);
      setSelectedFile(null);
    } catch {
      // エラーはSettingsPageで処理される
    }
  };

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

      {/* アバター画像 */}
      <div className={styles.avatarSection}>
        <h3 className={styles.subsectionTitle}>アバター画像</h3>

        <div className={styles.avatarContainer}>
          <div
            className={styles.avatarPreview}
            onClick={handleAvatarClick}
            role="button"
            tabIndex={0}
            onKeyDown={(e) => e.key === 'Enter' && handleAvatarClick()}
          >
            {avatarPreview ? (
              <img
                src={avatarPreview}
                alt="アバター"
                className={styles.avatarImage}
              />
            ) : (
              <div className={styles.avatarPlaceholder}>
                <span className={styles.avatarPlaceholderText}>
                  クリックして選択
                </span>
              </div>
            )}
          </div>

          <input
            type="file"
            ref={fileInputRef}
            onChange={handleFileChange}
            accept="image/jpeg,image/png"
            className={styles.fileInput}
            disabled={isUploadingAvatar}
          />

          <div className={styles.avatarActions}>
            {selectedFile && (
              <button
                type="button"
                onClick={handleAvatarUploadClick}
                className={styles.uploadButton}
                disabled={isUploadingAvatar}
              >
                {isUploadingAvatar ? 'アップロード中...' : 'アップロード'}
              </button>
            )}

            {profile.avatar_url && !selectedFile && (
              <button
                type="button"
                onClick={handleAvatarDeleteClick}
                className={styles.deleteButton}
                disabled={isUploadingAvatar}
              >
                {isUploadingAvatar ? '削除中...' : '削除'}
              </button>
            )}
          </div>
        </div>

        {errors.avatar && (
          <p className={styles.errorText}>{errors.avatar}</p>
        )}

        <p className={styles.helpText}>
          JPEG/PNG形式、最大5MB
        </p>
      </div>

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
