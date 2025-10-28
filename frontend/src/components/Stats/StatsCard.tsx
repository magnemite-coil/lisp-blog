import styles from './StatsCard.module.css';

interface StatsCardProps {
  label: string;
  value: number;
}

/**
 * 統計カードコンポーネント
 *
 * 単一の統計情報（総記事数、公開中、下書き、今月の投稿）を表示します。
 *
 * ✅ CSS Modules移行済み
 */
export function StatsCard({ label, value }: StatsCardProps) {
  return (
    <div className={styles.card}>
      <div className={styles.label}>
        {label}
      </div>
      <div className={styles.value}>
        {value}
      </div>
    </div>
  );
}
