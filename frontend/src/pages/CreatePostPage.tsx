import { useState } from 'react';
import { useNavigate, Link } from 'react-router-dom';
import { useForm } from 'react-hook-form';
import ReactMarkdown from 'react-markdown';
import { useAuth } from '../hooks/useAuth';
import * as postsApi from '../api/posts';
import type { CreatePostRequest } from '../types/Post';
import { StatusBadge } from '../components/PostTable/StatusBadge';
import styles from './CreatePostPage.module.css';

/**
 * 投稿作成ページ（Phase 2: エディタ強化）
 */
export function CreatePostPage() {
  const { isAuthenticated, isLoading } = useAuth();
  const navigate = useNavigate();
  const [isSubmitting, setIsSubmitting] = useState(false);
  const [error, setError] = useState<string>('');
  const [showPreview, setShowPreview] = useState(false);

  // タグと画像のローカルステート（Phase 4以降でバックエンドに送信予定）
  const [tags, setTags] = useState<string[]>([]);
  const [_featuredImage, _setFeaturedImage] = useState<string>();

  // React Hook Formのセットアップ
  const {
    register,
    handleSubmit,
    formState: { errors },
    watch,
  } = useForm<CreatePostRequest>();

  // リアルタイムプレビュー用に本文を監視
  const content = watch('content', '');

  /**
   * 未ログインの場合はログインページへリダイレクト
   */
  if (isLoading) {
    return (
      <div className={styles.loading}>
        <p className={styles.loadingText}>読み込み中...</p>
      </div>
    );
  }

  if (!isAuthenticated) {
    navigate('/login');
    return null;
  }

  /**
   * 投稿作成処理
   * 注意: タグと画像はまだバックエンドに送信されない（Phase 4以降で実装予定）
   */
  const onSubmit = async (data: CreatePostRequest, postStatus: 'draft' | 'published') => {
    try {
      setError('');
      setIsSubmitting(true);

      // 投稿作成（title, content, statusのみ送信）
      // TODO Phase 4: tags と featuredImage も送信する
      await postsApi.createPost({
        title: data.title,
        content: data.content,
        status: postStatus,
      });

      // 成功したらダッシュボードへリダイレクト
      navigate('/dashboard');
    } catch (err: any) {
      console.error('投稿の作成に失敗:', err);
      const message =
        err.response?.data?.message || '投稿の作成に失敗しました。';
      setError(message);
    } finally {
      setIsSubmitting(false);
    }
  };

  /**
   * 下書き保存ボタンのハンドラー
   */
  const handleSaveDraft = () => {
    handleSubmit((data) => onSubmit(data, 'draft'))();
  };

  /**
   * 公開ボタンのハンドラー
   */
  const handlePublish = () => {
    handleSubmit((data) => onSubmit(data, 'published'))();
  };

  /**
   * タグ追加処理
   */
  const handleAddTag = (e: React.KeyboardEvent<HTMLInputElement>) => {
    if (e.key === 'Enter') {
      e.preventDefault();
      const input = e.currentTarget;
      const newTag = input.value.trim();
      if (newTag && !tags.includes(newTag)) {
        setTags([...tags, newTag]);
        input.value = '';
      }
    }
  };

  /**
   * タグ削除処理
   */
  const handleRemoveTag = (tagToRemove: string) => {
    setTags(tags.filter((tag) => tag !== tagToRemove));
  };

  return (
    <div className={styles.container}>
      {/* カスタムヘッダー */}
      <header className={styles.header}>
        <div className={styles.headerLeft}>
          <Link to="/dashboard" className={styles.logo}>
            CMS
          </Link>
          <nav className={styles.navTabs}>
            <Link to="/dashboard" className={styles.navTab}>
              記事一覧
            </Link>
            <Link to="/posts/new" className={styles.navTabActive}>
              新規作成
            </Link>
          </nav>
        </div>
        <div className={styles.headerActions}>
          <button
            type="button"
            onClick={handlePublish}
            disabled={isSubmitting}
            className={styles.btnPrimary}
          >
            {isSubmitting ? '公開中...' : '公開する'}
          </button>
        </div>
      </header>

      {/* エラーメッセージ */}
      {error && (
        <div className={styles.errorBanner}>
          <p className={styles.errorText}>{error}</p>
        </div>
      )}

      {/* メインコンテナ（2カラム） */}
      <div className={styles.mainContainer}>
        {/* コンテンツエリア */}
        <div className={styles.contentArea}>
          <div className={styles.contentWrapper}>
            <form onSubmit={(e) => e.preventDefault()}>
              {/* ステータスバッジ */}
              <div className={styles.statusBadgeContainer}>
                <StatusBadge status="draft" />
              </div>

              {/* タイトル入力 */}
              <div className={styles.titleGroup}>
                <input
                  type="text"
                  className={styles.titleInput}
                  placeholder="記事のタイトル"
                  {...register('title', {
                    required: 'タイトルを入力してください',
                    maxLength: {
                      value: 255,
                      message: 'タイトルは255文字以内で入力してください',
                    },
                  })}
                />
                {errors.title && (
                  <p className={styles.titleError}>{errors.title.message}</p>
                )}
              </div>

              {/* 本文入力 / プレビュー */}
              {!showPreview ? (
                // 編集モード
                <div className={styles.editorContainer}>
                  <textarea
                    {...register('content', {
                      required: '本文を入力してください',
                      maxLength: {
                        value: 100000,
                        message: '本文は100,000文字以内で入力してください',
                      },
                    })}
                    className={styles.editorTextarea}
                    placeholder="Markdownで本文を書く...

# 見出し

段落テキスト...

```javascript
const code = 'example';
```

- リスト項目"
                  />
                  {errors.content && (
                    <p className={styles.contentError}>{errors.content.message}</p>
                  )}
                </div>
              ) : (
                // プレビューモード
                <div className={styles.previewContainer}>
                  <div className="prose prose-invert max-w-none">
                    <ReactMarkdown>{content || '*プレビューがありません*'}</ReactMarkdown>
                  </div>
                </div>
              )}

              {/* エディターアクション */}
              <div className={styles.editorActions}>
                <button
                  type="button"
                  onClick={() => setShowPreview(!showPreview)}
                  className={styles.btnOutline}
                >
                  {showPreview ? '編集' : 'プレビュー'}
                </button>
                <button
                  type="button"
                  onClick={handleSaveDraft}
                  disabled={isSubmitting}
                  className={styles.btnSave}
                >
                  下書き保存
                </button>
              </div>
            </form>
          </div>
        </div>

        {/* サイドバー */}
        <aside className={styles.sidebar}>
          {/* タグセクション */}
          <div className={styles.sidebarSection}>
            <h3 className={styles.sectionTitle}>タグ</h3>
            {tags.length > 0 && (
              <div className={styles.tagList}>
                {tags.map((tag) => (
                  <span key={tag} className={styles.tagItem}>
                    {tag}
                    <span
                      className={styles.tagRemove}
                      onClick={() => handleRemoveTag(tag)}
                    >
                      ×
                    </span>
                  </span>
                ))}
              </div>
            )}
            <input
              type="text"
              className={styles.tagInput}
              placeholder="タグを追加 (Enterで確定)"
              onKeyDown={handleAddTag}
            />
          </div>

          {/* アイキャッチ画像セクション */}
          <div className={styles.sidebarSection}>
            <h3 className={styles.sectionTitle}>アイキャッチ画像</h3>
            <div className={styles.mediaPreview}>
              <div className={styles.mediaPreviewText}>画像をアップロード</div>
              <div className={styles.mediaPreviewHint}>推奨: 1200×630px</div>
            </div>
          </div>
        </aside>
      </div>
    </div>
  );
}
