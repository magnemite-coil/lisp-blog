import { useState, useEffect } from 'react';
import { useNavigate, useParams, Link } from 'react-router-dom';
import { useForm } from 'react-hook-form';
import ReactMarkdown from 'react-markdown';
import { useAuth } from '../hooks/useAuth';
import * as postsApi from '../api/posts';
import type { UpdatePostRequest } from '../types/Post';
import { StatusBadge } from '../components/PostTable/StatusBadge';
import styles from './EditPostPage.module.css';

/**
 * 投稿編集ページ（Phase 2: エディタ強化）
 */
export function EditPostPage() {
  const { id } = useParams<{ id: string }>();
  const { isAuthenticated, isLoading: authLoading } = useAuth();
  const navigate = useNavigate();
  const [isSubmitting, setIsSubmitting] = useState(false);
  const [isLoading, setIsLoading] = useState(true);
  const [error, setError] = useState<string>('');
  const [showPreview, setShowPreview] = useState(false);
  const [status, setStatus] = useState<'draft' | 'published'>('draft');

  // タグと画像のローカルステート（Phase 4以降でバックエンドに送信予定）
  const [tags, setTags] = useState<string[]>([]);
  const [_featuredImage, _setFeaturedImage] = useState<string>();

  // React Hook Formのセットアップ
  const {
    register,
    handleSubmit,
    formState: { errors },
    watch,
    setValue,
  } = useForm<UpdatePostRequest>();

  // リアルタイムプレビュー用に本文を監視
  const content = watch('content', '');

  /**
   * 未ログインの場合はログインページへリダイレクト
   */
  useEffect(() => {
    if (!authLoading && !isAuthenticated) {
      navigate('/login');
    }
  }, [authLoading, isAuthenticated, navigate]);

  /**
   * 投稿データを取得
   */
  useEffect(() => {
    if (id) {
      fetchPost(parseInt(id, 10));
    }
  }, [id]);

  /**
   * 投稿データ取得関数
   */
  const fetchPost = async (postId: number) => {
    try {
      setError('');
      setIsLoading(true);
      const post = await postsApi.getPost(postId);

      // フォームに値をセット
      setValue('title', post.title);
      setValue('content', post.content);
      setValue('status', post.status);

      // ステータスを状態にセット
      setStatus(post.status);
    } catch (err: any) {
      console.error('投稿の取得に失敗:', err);
      setError('投稿の取得に失敗しました。');
    } finally {
      setIsLoading(false);
    }
  };

  /**
   * 投稿更新処理
   */
  const onSubmit = async (data: UpdatePostRequest, postStatus: 'draft' | 'published') => {
    if (!id) return;

    try {
      setError('');
      setIsSubmitting(true);

      // 投稿更新（statusを含める）
      await postsApi.updatePost(parseInt(id, 10), { ...data, status: postStatus });

      // ステータスを更新
      setStatus(postStatus);
    } catch (err: any) {
      console.error('投稿の更新に失敗:', err);
      const message =
        err.response?.data?.message || '投稿の更新に失敗しました。';
      setError(message);
    } finally {
      setIsSubmitting(false);
    }
  };

  /**
   * 保存ボタンのハンドラー（現在のステータスを維持）
   */
  const handleSave = () => {
    handleSubmit((data) => onSubmit(data, status))();
  };

  /**
   * ステータス切り替えボタンのハンドラー
   */
  const handleToggleStatus = () => {
    const newStatus = status === 'draft' ? 'published' : 'draft';
    handleSubmit((data) => onSubmit(data, newStatus))();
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

  if (isLoading) {
    return (
      <div className={styles.loading}>
        <p className={styles.loadingText}>読み込み中...</p>
      </div>
    );
  }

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
            <span className={styles.navTabActive}>編集中</span>
          </nav>
        </div>
        <div className={styles.headerActions}>
          <button
            type="button"
            onClick={handleToggleStatus}
            disabled={isSubmitting}
            className={styles.btnPrimary}
          >
            {isSubmitting
              ? status === 'draft'
                ? '公開中...'
                : '非公開化中...'
              : status === 'draft'
                ? '公開する'
                : '非公開にする'}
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
                <StatusBadge status={status} />
              </div>

              {/* タイトル入力 */}
              <div className={styles.titleGroup}>
                <input
                  type="text"
                  className={styles.titleInput}
                  placeholder="記事のタイトル"
                  {...register('title', {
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
                  onClick={handleSave}
                  disabled={isSubmitting}
                  className={styles.btnSave}
                >
                  {isSubmitting ? '保存中...' : '保存'}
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
