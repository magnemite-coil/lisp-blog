import { useState } from 'react';
import { useNavigate } from 'react-router-dom';
import { useForm } from 'react-hook-form';
import ReactMarkdown from 'react-markdown';
import { useAuth } from '../hooks/useAuth';
import {
  EditorLayout,
  EditorHeader,
  PropertiesPanel,
} from '../components/Editor';
import * as postsApi from '../api/posts';
import type { CreatePostRequest } from '../types/Post';

/**
 * 投稿作成ページ（Phase 2: エディタ強化）
 */
export function CreatePostPage() {
  const { isAuthenticated, isLoading } = useAuth();
  const navigate = useNavigate();
  const [isSubmitting, setIsSubmitting] = useState(false);
  const [error, setError] = useState<string>('');
  const [showPreview, setShowPreview] = useState(false);
  const [status] = useState<'draft' | 'published'>('draft');

  // タグと画像のローカルステート（Phase 4以降でバックエンドに送信予定）
  const [tags, setTags] = useState<string[]>([]);
  const [featuredImage, setFeaturedImage] = useState<string>();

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
      <div className="min-h-screen bg-[#262335] flex items-center justify-center">
        <p className="text-[#b8b8b8]">読み込み中...</p>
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
  const onSubmit = async (data: CreatePostRequest) => {
    try {
      setError('');
      setIsSubmitting(true);

      // 投稿作成（title, content, statusのみ送信）
      // TODO Phase 4: tags と featuredImage も送信する
      await postsApi.createPost({
        title: data.title,
        content: data.content,
        status,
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
   * 保存ボタンのハンドラー（現在のstatusで保存）
   */
  const handleSave = () => {
    handleSubmit(onSubmit)();
  };

  return (
    <EditorLayout>
      {/* Synthwave '84 ヘッダー */}
      <EditorHeader
        onPublish={handleSave}
        isPublishing={isSubmitting}
        status={status}
      />

      {/* 2カラムグリッド */}
      <EditorLayout.Content>

        {/* 中央エディタ */}
        <EditorLayout.Main>
          {/* エラーメッセージ */}
          {error && (
            <div className="mx-8 mt-4 rounded-md bg-[#fe4450]/20 border border-[#fe4450] p-4">
              <p className="text-sm text-[#fe4450]">{error}</p>
            </div>
          )}

          {/* エディタエリア */}
          <div className="flex-1 px-10 py-10 overflow-y-auto max-w-4xl mx-auto">
            <form onSubmit={(e) => e.preventDefault()}>
              {/* タイトル入力 */}
              <div className="mb-6">
                <input
                  type="text"
                  className={`w-full bg-transparent border-none text-5xl text-[#c9c5bc] font-bold outline-none placeholder-[#848bbd] ${
                    errors.title ? 'text-[#fe4450]' : ''
                  }`}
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
                  <p className="mt-2 text-sm text-[#fe4450]">
                    {errors.title.message}
                  </p>
                )}
              </div>

              {/* 本文入力 / プレビュー */}
              <div className="mb-6">
                {!showPreview ? (
                  // 編集モード
                  <div
                    className="border border-[#ff7edb] rounded-lg bg-[#2a2139]"
                    style={{ boxShadow: '0 0 10px rgba(255, 126, 219, 0.2)' }}
                  >
                    <textarea
                      {...register('content', {
                        required: '本文を入力してください',
                        maxLength: {
                          value: 100000,
                          message: '本文は100,000文字以内で入力してください',
                        },
                      })}
                      rows={20}
                      className={`w-full bg-transparent border-none p-5 text-[#c9c5bc] outline-none resize-y font-mono text-base leading-relaxed placeholder-[#848bbd] ${
                        errors.content ? 'text-[#fe4450]' : ''
                      }`}
                      placeholder="Markdownで本文を書く...

# 見出し

段落テキスト...

```javascript
const code = 'example';
```

- リスト項目"
                      style={{ minHeight: '500px' }}
                    />
                    {errors.content && (
                      <p className="px-5 pb-3 text-sm text-[#fe4450]">
                        {errors.content.message}
                      </p>
                    )}
                  </div>
                ) : (
                  // プレビューモード
                  <div className="w-full min-h-[500px] px-5 py-4 bg-[#2a2139] border border-[#34294f] rounded-lg">
                    <div className="prose prose-invert max-w-none">
                      <ReactMarkdown>{content || '*プレビューがありません*'}</ReactMarkdown>
                    </div>
                  </div>
                )}
              </div>

              {/* エディターアクション */}
              <div className="flex gap-4 justify-start">
                <button
                  type="button"
                  onClick={() => setShowPreview(!showPreview)}
                  className="px-5 py-2.5 text-[#36f9f6] border-2 border-[#36f9f6] rounded-md font-medium transition-all hover:bg-[#36f9f6]/10"
                  style={{
                    textShadow: '0 0 8px #36f9f6',
                    boxShadow: '0 0 10px rgba(54, 249, 246, 0.3)',
                  }}
                >
                  {showPreview ? '編集' : 'プレビュー'}
                </button>
                <button
                  type="button"
                  onClick={handleSave}
                  disabled={isSubmitting}
                  className="px-5 py-2.5 text-[#36f9f6] border-2 border-[#36f9f6] rounded-md font-medium transition-all disabled:opacity-50 hover:bg-[#36f9f6]/10"
                  style={{
                    textShadow: '0 0 8px #36f9f6',
                    boxShadow: '0 0 10px rgba(54, 249, 246, 0.3)',
                  }}
                >
                  下書き保存
                </button>
              </div>
            </form>
          </div>
        </EditorLayout.Main>

        {/* 右プロパティパネル */}
        <EditorLayout.Properties>
          <PropertiesPanel
            tags={tags}
            onTagsChange={setTags}
            featuredImage={featuredImage}
            onFeaturedImageChange={setFeaturedImage}
          />
        </EditorLayout.Properties>
      </EditorLayout.Content>
    </EditorLayout>
  );
}
