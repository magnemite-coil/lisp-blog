import type { ReactNode } from 'react';

/**
 * プロパティセクションのProps
 */
interface PropertySectionProps {
  /** セクションのタイトル */
  title: string;
  /** セクションの内容 */
  children: ReactNode;
}

/**
 * プロパティパネル内のセクション区切りコンポーネント
 *
 * 各設定セクション（Status、Publish Settings など）を視覚的に区切ります。
 */
export function PropertySection({ title, children }: PropertySectionProps) {
  return (
    <div className="mb-6 pb-6 border-b border-gray-700 last:border-b-0">
      <h3 className="text-sm font-semibold text-gray-300 mb-3">{title}</h3>
      {children}
    </div>
  );
}
