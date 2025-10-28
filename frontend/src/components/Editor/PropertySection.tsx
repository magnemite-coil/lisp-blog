import type { ReactNode } from 'react';
import styles from './PropertySection.module.css';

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
 *
 * ✅ CSS Modules移行済み
 */
export function PropertySection({ title, children }: PropertySectionProps) {
  return (
    <div className={styles.section}>
      <h3 className={styles.title}>{title}</h3>
      {children}
    </div>
  );
}
