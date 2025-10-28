import { Link } from 'react-router-dom';
import styles from './Header.module.css';

/**
 * ヘッダーコンポーネント
 *
 * Synthwave '84テーマのヘッダーを表示します。
 * ロゴ、ナビゲーションタブ、新規記事ボタンを含みます。
 *
 * ✅ CSS Modules移行済み
 * - インラインスタイルを削除
 * - JavaScriptイベントハンドラーを削除（CSSでホバー実装）
 * - Design Tokensを使用してピクセル値を置き換え
 */
export function Header() {
  return (
    <header className={styles.header}>
      {/* 左側: ロゴ + ナビゲーションタブ */}
      <div className={styles.leftSection}>
        {/* ロゴ */}
        <Link to="/dashboard" className={styles.logo}>
          CMS
        </Link>

        {/* ナビゲーションタブ */}
        <nav className={styles.nav}>
          <Link to="/dashboard" className={styles.navLink}>
            検索
          </Link>
          <div className={styles.navLinkDisabled} title="近日公開予定">
            通知
          </div>
          <div className={styles.navLinkDisabled} title="近日公開予定">
            設定
          </div>
        </nav>
      </div>

      {/* 右側: 新規記事ボタン */}
      <div className={styles.buttonWrapper}>
        <Link to="/posts/new" className={styles.newPostButton}>
          + 新規記事
        </Link>
      </div>
    </header>
  );
}
