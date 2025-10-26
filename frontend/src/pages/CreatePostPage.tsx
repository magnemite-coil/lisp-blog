import { useState } from 'react';
import { useNavigate } from 'react-router-dom';
import { useForm } from 'react-hook-form';
import ReactMarkdown from 'react-markdown';
import { useAuth } from '../hooks/useAuth';
import { EditorLayout, EditorTopNav, EditorSidebar } from '../components/Editor';
import * as postsApi from '../api/posts';
import type { CreatePostRequest } from '../types/Post';

/**
 * 投稿作成ページ（Phase 1: 3カラムレイアウト + ダークモード）
 */
export function CreatePostPage() {
  const { isAuthenticated, isLoading } = useAuth();
  const navigate = useNavigate();
  const [isSubmitting, setIsSubmitting] = useState(false);
  const [error, setError] = useState<string>('');
  const [showPreview, setShowPreview] = useState(false);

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
      <div className="min-h-screen bg-gray-900 flex items-center justify-center">
        <p className="text-gray-400">読み込み中...</p>
      </div>
    );
  }

  if (!isAuthenticated) {
    navigate('/login');
    return null;
  }

  /**
   * 投稿作成処理
   */
  const onSubmit = async (data: CreatePostRequest) => {
    try {
      setError('');
      setIsSubmitting(true);

      // 投稿作成
      await postsApi.createPost(data);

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
   * 下書きとして保存
   */
  const handleSaveDraft = () => {
    handleSubmit((data) => onSubmit({ ...data, status: 'draft' }))();
  };

  /**
   * 公開する
   */
  const handlePublish = () => {
    handleSubmit((data) => onSubmit({ ...data, status: 'published' }))();
  };

  return (
    <EditorLayout>
      {/* トップナビゲーション */}
      <EditorTopNav
        breadcrumb="Editor / New Article"
        actions={
          <>
            <button
              type="button"
              onClick={() => setShowPreview(!showPreview)}
              className="px-4 py-2 text-sm font-medium text-gray-300 bg-gray-700 rounded-md hover:bg-gray-600 transition-colors"
            >
              {showPreview ? '編集' : 'プレビュー'}
            </button>
            <button
              type="button"
              onClick={handleSaveDraft}
              disabled={isSubmitting}
              className="px-4 py-2 text-sm font-medium text-gray-300 bg-gray-700 rounded-md hover:bg-gray-600 transition-colors disabled:opacity-50"
            >
              下書き保存
            </button>
            <button
              type="button"
              onClick={handlePublish}
              disabled={isSubmitting}
              className="px-4 py-2 text-sm font-medium text-white bg-blue-600 rounded-md hover:bg-blue-700 transition-colors disabled:opacity-50"
            >
              {isSubmitting ? '投稿中...' : '公開する'}
            </button>
          </>
        }
      />

      {/* 3カラムグリッド */}
      <EditorLayout.Content>
        {/* 左サイドバー */}
        <EditorLayout.Sidebar>
          <EditorSidebar />
        </EditorLayout.Sidebar>

        {/* 中央エディタ */}
        <EditorLayout.Main>
          {/* エラーメッセージ */}
          {error && (
            <div className="mx-8 mt-4 rounded-md bg-red-900/50 border border-red-700 p-4">
              <p className="text-sm text-red-200">{error}</p>
            </div>
          )}

          {/* エディタエリア */}
          <div className="flex-1 px-8 py-6 overflow-y-auto">
            <form onSubmit={(e) => e.preventDefault()}>
              {/* タイトル入力 */}
              <div className="mb-6">
                <input
                  type="text"
                  className={`w-full bg-transparent border-none text-4xl text-gray-100 font-bold outline-none placeholder-gray-500 ${
                    errors.title ? 'text-red-400' : ''
                  }`}
                  placeholder="Article Title"
                  {...register('title', {
                    required: 'タイトルを入力してください',
                    maxLength: {
                      value: 255,
                      message: 'タイトルは255文字以内で入力してください',
                    },
                  })}
                />
                {errors.title && (
                  <p className="mt-2 text-sm text-red-400">
                    {errors.title.message}
                  </p>
                )}
              </div>

              {/* 本文入力 / プレビュー */}
              <div className="mb-6">
                {!showPreview ? (
                  // 編集モード
                  <>
                    <textarea
                      rows={20}
                      className={`w-full bg-transparent border-none text-gray-100 outline-none resize-none font-mono text-base leading-relaxed placeholder-gray-500 ${
                        errors.content ? 'text-red-400' : ''
                      }`}
                      placeholder="Start writing..."
                      {...register('content', {
                        required: '本文を入力してください',
                        maxLength: {
                          value: 100000,
                          message: '本文は100,000文字以内で入力してください',
                        },
                      })}
                    />
                    {errors.content && (
                      <p className="mt-2 text-sm text-red-400">
                        {errors.content.message}
                      </p>
                    )}
                  </>
                ) : (
                  // プレビューモード
                  <div className="w-full min-h-[500px] px-4 py-3 bg-gray-800 border border-gray-700 rounded-md">
                    <div className="prose prose-invert max-w-none">
                      <ReactMarkdown>{content || '*プレビューがありません*'}</ReactMarkdown>
                    </div>
                  </div>
                )}
              </div>
            </form>
          </div>
        </EditorLayout.Main>

        {/* 右プロパティパネル（Phase 3で実装予定） */}
        <EditorLayout.Properties>
          <div className="p-6">
            <div className="mb-6 pb-6 border-b border-gray-700">
              <h3 className="text-sm font-semibold text-gray-300 mb-3">
                Status
              </h3>
              <div className="grid grid-cols-2 gap-2">
                <div className="p-3 bg-blue-500/10 border-2 border-blue-500 rounded-lg text-center cursor-pointer">
                  <div className="text-xl mb-1">📝</div>
                  <div className="text-xs text-gray-400">Draft</div>
                </div>
                <div className="p-3 bg-gray-700 border-2 border-gray-700 rounded-lg text-center opacity-50">
                  <div className="text-xl mb-1">✅</div>
                  <div className="text-xs text-gray-400">Publish</div>
                </div>
              </div>
            </div>

            <div className="mb-6 pb-6 border-b border-gray-700">
              <h3 className="text-sm font-semibold text-gray-300 mb-3">
                Organization
              </h3>
              <p className="text-xs text-gray-400">
                カテゴリ・タグ機能は Phase 4 で実装予定です
              </p>
            </div>

            <div>
              <h3 className="text-sm font-semibold text-gray-300 mb-3">
                SEO
              </h3>
              <p className="text-xs text-gray-400">
                SEO設定は Phase 4 で実装予定です
              </p>
            </div>
          </div>
        </EditorLayout.Properties>
      </EditorLayout.Content>
    </EditorLayout>
  );
}
