import type { ReactNode } from 'react';

/**
 * EditorTopNav - エディタのトップナビゲーション
 *
 * ロゴ、パンくずリスト、アクションボタンを表示します。
 */

interface EditorTopNavProps {
  breadcrumb: string;
  actions?: ReactNode;
}

export function EditorTopNav({ breadcrumb, actions }: EditorTopNavProps) {
  return (
    <nav className="bg-gray-800 border-b border-gray-700 px-6 py-3 flex justify-between items-center">
      {/* 左側: ロゴとパンくずリスト */}
      <div className="flex items-center gap-8">
        <div className="text-xl font-bold text-blue-500">
          📊 ContentHub
        </div>
        <div className="text-sm text-gray-400">
          {breadcrumb}
        </div>
      </div>

      {/* 右側: アクションボタン */}
      {actions && (
        <div className="flex items-center gap-3">
          {actions}
        </div>
      )}
    </nav>
  );
}
