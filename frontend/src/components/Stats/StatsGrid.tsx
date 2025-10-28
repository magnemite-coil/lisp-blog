import { StatsCard } from './StatsCard';
import type { Stats } from '../../types/Stats';
import styles from './StatsGrid.module.css';

interface StatsGridProps {
  stats: Stats;
}

/**
 * 統計グリッドコンポーネント
 *
 * 4つの統計カード（総記事数、公開中、下書き、今月の投稿）をグリッド形式で表示します。
 *
 * ✅ CSS Modules移行済み
 */
export function StatsGrid({ stats }: StatsGridProps) {
  return (
    <div className={styles.grid}>
      <StatsCard label="総記事数" value={stats.totalPosts} />
      <StatsCard label="公開中" value={stats.publishedPosts} />
      <StatsCard label="下書き" value={stats.draftPosts} />
      <StatsCard label="今月の投稿" value={stats.monthlyPosts} />
    </div>
  );
}
