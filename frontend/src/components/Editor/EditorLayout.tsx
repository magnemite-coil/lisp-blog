import type { ReactNode } from 'react';
import styles from './EditorLayout.module.css';

/**
 * EditorLayout - 3カラムレイアウトのラッパー
 *
 * 左サイドバー（300px）、中央エディタ（flex-1）、右プロパティパネル（350px）
 * の3カラムレイアウトを提供します。
 *
 * ✅ CSS Modules移行済み
 */

interface EditorLayoutProps {
  children: ReactNode;
}

export function EditorLayout({ children }: EditorLayoutProps) {
  return (
    <div className={styles.layout}>
      {children}
    </div>
  );
}

/**
 * EditorLayout.Sidebar - 右サイドバー（旧左サイドバーをリネーム）
 */
interface SidebarProps {
  children: ReactNode;
}

EditorLayout.Sidebar = function Sidebar({ children }: SidebarProps) {
  return (
    <aside className={styles.sidebar}>
      {children}
    </aside>
  );
};

/**
 * EditorLayout.Main - 中央エディタエリア
 */
interface MainProps {
  children: ReactNode;
}

EditorLayout.Main = function Main({ children }: MainProps) {
  return (
    <main className={styles.main}>
      {children}
    </main>
  );
};

/**
 * EditorLayout.Properties - 右プロパティパネル（廃止予定、Sidebarに統合）
 */
interface PropertiesProps {
  children: ReactNode;
}

EditorLayout.Properties = function Properties({ children }: PropertiesProps) {
  return (
    <aside className={styles.sidebar}>
      {children}
    </aside>
  );
};

/**
 * EditorLayout.Content - 2カラムグリッドコンテナ（中央エディタ + 右サイドバー）
 */
interface ContentProps {
  children: ReactNode;
}

EditorLayout.Content = function Content({ children }: ContentProps) {
  return (
    <div className={styles.content}>
      {children}
    </div>
  );
};
