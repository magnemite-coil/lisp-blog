import { useNavigate, useLocation } from 'react-router-dom';
import styles from './EditorHeader.module.css';

/**
 * EditorHeader - Synthwave '84テーマのヘッダー
 *
 * ロゴ、ナビゲーションタブ、公開ボタンを含むヘッダーコンポーネント。
 * 左サイドバーに代わり、ナビゲーションをヘッダーに統合します。
 *
 * ✅ CSS Modules移行済み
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
    <header className={styles.header}>
      {/* 左側: ロゴ + ナビタブ */}
      <div className={styles.left}>
        {/* ロゴ */}
        <div
          className={styles.logo}
          onClick={() => navigate('/dashboard')}
        >
          CMS
        </div>

        {/* ナビゲーションタブ */}
        <nav className={styles.nav}>
          <button
            onClick={() => navigate('/dashboard')}
            className={!isEditorPage ? styles.navButtonActive : styles.navButton}
          >
            記事一覧
          </button>
          <button
            onClick={() => navigate('/posts/new')}
            className={isEditorPage ? styles.navButtonActive : styles.navButton}
          >
            新規作成
          </button>
        </nav>
      </div>

      {/* 右側: 公開ボタン */}
      <button
        onClick={onPublish}
        disabled={isPublishing}
        className={styles.publishButton}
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
