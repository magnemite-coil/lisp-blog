import { useState, useEffect, useRef } from 'react';
import { useNavigate, useParams } from 'react-router-dom';
import { useForm } from 'react-hook-form';
import ReactMarkdown from 'react-markdown';
import { useAuth } from '../hooks/useAuth';
import { useWordCount } from '../hooks/useWordCount';
import { useReadingTime } from '../hooks/useReadingTime';
import { EditorLayout, EditorTopNav, EditorSidebar, FormattingBar } from '../components/Editor';
import type { FormatType } from '../components/Editor';
import * as postsApi from '../api/posts';
import type { UpdatePostRequest } from '../types/Post';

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
  const textareaRef = useRef<HTMLTextAreaElement>(null);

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

  // 文字数カウントと読了時間の計算
  const wordCount = useWordCount(content);
  const readingTime = useReadingTime(wordCount);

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
  const onSubmit = async (data: UpdatePostRequest) => {
    if (!id) return;

    try {
      setError('');
      setIsSubmitting(true);

      // 投稿更新
      await postsApi.updatePost(parseInt(id, 10), data);

      // 成功したらダッシュボードへリダイレクト
      navigate('/dashboard');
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

  /**
   * Markdownフォーマット処理
   */
  const handleFormat = (type: FormatType) => {
    const textarea = textareaRef.current;
    if (!textarea || !content) return;

    const start = textarea.selectionStart;
    const end = textarea.selectionEnd;
    const selectedText = content.substring(start, end);
    const beforeText = content.substring(0, start);
    const afterText = content.substring(end);

    let newText = '';
    let cursorOffset = 0;

    switch (type) {
      case 'bold':
        newText = `**${selectedText || 'bold text'}**`;
        cursorOffset = selectedText ? 2 : 2;
        break;
      case 'italic':
        newText = `*${selectedText || 'italic text'}*`;
        cursorOffset = selectedText ? 1 : 1;
        break;
      case 'h1':
        newText = `# ${selectedText || 'Heading 1'}`;
        cursorOffset = 2;
        break;
      case 'h2':
        newText = `## ${selectedText || 'Heading 2'}`;
        cursorOffset = 3;
        break;
      case 'h3':
        newText = `### ${selectedText || 'Heading 3'}`;
        cursorOffset = 4;
        break;
      case 'link':
        newText = `[${selectedText || 'link text'}](url)`;
        cursorOffset = selectedText ? selectedText.length + 3 : 10;
        break;
      case 'image':
        newText = `![${selectedText || 'alt text'}](image-url)`;
        cursorOffset = selectedText ? selectedText.length + 4 : 11;
        break;
      case 'code':
        newText = `\`${selectedText || 'code'}\``;
        cursorOffset = selectedText ? 1 : 1;
        break;
      case 'quote':
        newText = `> ${selectedText || 'quote'}`;
        cursorOffset = 2;
        break;
      case 'list':
        newText = `- ${selectedText || 'list item'}`;
        cursorOffset = 2;
        break;
    }

    const updatedContent = beforeText + newText + afterText;
    setValue('content', updatedContent);

    // カーソル位置を調整
    setTimeout(() => {
      textarea.focus();
      textarea.setSelectionRange(start + cursorOffset, start + cursorOffset);
    }, 0);
  };

  if (isLoading) {
    return (
      <div className="min-h-screen bg-gray-900 flex items-center justify-center">
        <p className="text-gray-300">読み込み中...</p>
      </div>
    );
  }

  return (
    <EditorLayout>
      {/* トップナビゲーション */}
      <EditorTopNav
        breadcrumb="Editor / Edit Article"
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
              {isSubmitting ? '更新中...' : '更新する'}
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
              <div className="mb-3">
                <input
                  type="text"
                  className={`w-full bg-transparent border-none text-5xl text-gray-100 font-bold outline-none placeholder-gray-500 ${
                    errors.title ? 'text-red-400' : ''
                  }`}
                  placeholder="Article Title"
                  {...register('title', {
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

              {/* メタ情報 */}
              <div className="flex gap-5 mb-6 text-sm text-gray-400">
                <span>📅 {new Date().toLocaleDateString('ja-JP')}</span>
                <span>✏️ {wordCount} words</span>
                <span>⏱️ {readingTime} min read</span>
              </div>

              {/* 本文入力 / プレビュー */}
              <div className="mb-6">
                {!showPreview ? (
                  // 編集モード
                  <>
                    {/* フォーマッティングツールバー */}
                    <FormattingBar onFormat={handleFormat} />

                    <textarea
                      {...register('content', {
                        maxLength: {
                          value: 100000,
                          message: '本文は100,000文字以内で入力してください',
                        },
                      })}
                      ref={(e) => {
                        register('content').ref(e);
                        textareaRef.current = e;
                      }}
                      rows={20}
                      className={`w-full bg-transparent border-none text-gray-100 outline-none resize-none font-mono text-base leading-relaxed placeholder-gray-500 ${
                        errors.content ? 'text-red-400' : ''
                      }`}
                      placeholder="Start writing..."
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
