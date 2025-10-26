import type { ReactNode } from 'react';

/**
 * EditorLayout - 3カラムレイアウトのラッパー
 *
 * 左サイドバー（300px）、中央エディタ（flex-1）、右プロパティパネル（350px）
 * の3カラムレイアウトを提供します。
 */

interface EditorLayoutProps {
  children: ReactNode;
}

export function EditorLayout({ children }: EditorLayoutProps) {
  return (
    <div className="h-screen flex flex-col bg-gray-900">
      {children}
    </div>
  );
}

/**
 * EditorLayout.Sidebar - 左サイドバー
 */
interface SidebarProps {
  children: ReactNode;
}

EditorLayout.Sidebar = function Sidebar({ children }: SidebarProps) {
  return (
    <aside className="hidden lg:block bg-gray-800 border-r border-gray-700 overflow-y-auto">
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
    <main className="flex flex-col overflow-hidden">
      {children}
    </main>
  );
};

/**
 * EditorLayout.Properties - 右プロパティパネル
 */
interface PropertiesProps {
  children: ReactNode;
}

EditorLayout.Properties = function Properties({ children }: PropertiesProps) {
  return (
    <aside className="hidden md:block bg-gray-800 border-l border-gray-700 overflow-y-auto">
      {children}
    </aside>
  );
};

/**
 * EditorLayout.Content - 3カラムグリッドコンテナ
 */
interface ContentProps {
  children: ReactNode;
}

EditorLayout.Content = function Content({ children }: ContentProps) {
  return (
    <div className="flex-1 grid grid-cols-1 md:grid-cols-[1fr_350px] lg:grid-cols-[300px_1fr_350px] overflow-hidden">
      {children}
    </div>
  );
};
