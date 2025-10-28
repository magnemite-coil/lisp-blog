import type { ReactNode } from 'react';
import styles from './EditorTopNav.module.css';

/**
 * EditorTopNav - エディタのトップナビゲーション
 *
 * ロゴ、パンくずリスト、アクションボタンを表示します。
 *
 * ✅ CSS Modules移行済み
 */

interface EditorTopNavProps {
  breadcrumb: string;
  actions?: ReactNode;
}

export function EditorTopNav({ breadcrumb, actions }: EditorTopNavProps) {
  return (
    <nav className={styles.nav}>
      {/* 左側: ロゴとパンくずリスト */}
      <div className={styles.left}>
        <div className={styles.logo}>
          📊 ContentHub
        </div>
        <div className={styles.breadcrumb}>
          {breadcrumb}
        </div>
      </div>

      {/* 右側: アクションボタン */}
      {actions && (
        <div className={styles.actions}>
          {actions}
        </div>
      )}
    </nav>
  );
}
