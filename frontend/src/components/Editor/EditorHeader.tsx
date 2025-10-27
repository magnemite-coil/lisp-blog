import { useNavigate, useLocation } from 'react-router-dom';

/**
 * EditorHeader - Synthwave '84テーマのヘッダー
 *
 * ロゴ、ナビゲーションタブ、公開ボタンを含むヘッダーコンポーネント。
 * 左サイドバーに代わり、ナビゲーションをヘッダーに統合します。
 */

interface EditorHeaderProps {
  /** 公開ボタンのクリックハンドラー */
  onPublish: () => void;
  /** 公開処理中かどうか */
  isPublishing?: boolean;
  /** 現在のステータス（draft or published） */
  status?: 'draft' | 'published';
}

export function EditorHeader({ onPublish, isPublishing = false, status = 'draft' }: EditorHeaderProps) {
  const navigate = useNavigate();
  const location = useLocation();

  const isEditorPage = location.pathname === '/posts/new' || location.pathname.includes('/posts/') && location.pathname.includes('/edit');

  return (
    <header className="bg-synthwave-bg-secondary h-20 flex items-center justify-between px-8 border-b border-synthwave-border">
      {/* 左側: ロゴ + ナビタブ */}
      <div className="flex items-center gap-8">
        {/* ロゴ */}
        <div
          className="text-3xl font-bold text-synthwave-neon-yellow cursor-pointer"
          style={{ textShadow: '0 0 10px #fede5d' }}
          onClick={() => navigate('/dashboard')}
        >
          CMS
        </div>

        {/* ナビゲーションタブ */}
        <nav className="flex gap-2">
          <button
            onClick={() => navigate('/dashboard')}
            className={`px-5 py-2 text-lg rounded-md transition-all ${
              !isEditorPage
                ? 'text-synthwave-neon-cyan'
                : 'text-synthwave-neon-cyan'
            }`}
            style={{
              textShadow: !isEditorPage ? '0 0 10px #36f9f6' : '0 0 6px #36f9f6',
            }}
          >
            記事一覧
          </button>
          <button
            onClick={() => navigate('/posts/new')}
            className={`px-5 py-2 text-lg rounded-md transition-all ${
              isEditorPage
                ? 'text-synthwave-neon-cyan'
                : 'text-synthwave-neon-cyan'
            }`}
            style={{
              textShadow: isEditorPage ? '0 0 10px #36f9f6' : '0 0 6px #36f9f6',
            }}
          >
            新規作成
          </button>
        </nav>
      </div>

      {/* 右側: 公開ボタン */}
      <button
        onClick={onPublish}
        disabled={isPublishing}
        className="px-5 py-2.5 text-synthwave-neon-cyan border-2 border-synthwave-neon-cyan rounded-md font-medium transition-all disabled:opacity-50 disabled:cursor-not-allowed hover:bg-synthwave-neon-cyan hover:bg-opacity-10"
        style={{
          textShadow: '0 0 8px #36f9f6',
          boxShadow: '0 0 10px rgba(54, 249, 246, 0.3)',
        }}
      >
        {isPublishing
          ? status === 'draft'
            ? '保存中...'
            : '公開中...'
          : status === 'draft'
            ? '下書き保存'
            : '公開する'}
      </button>
    </header>
  );
}
