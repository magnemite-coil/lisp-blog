import styles from './StatusBadge.module.css';

interface StatusBadgeProps {
  status: 'draft' | 'published';
}

/**
 * ステータスバッジコンポーネント
 *
 * 投稿のステータス（公開中/下書き）を表示します。
 *
 * ✅ CSS Modules移行済み
 */
export function StatusBadge({ status }: StatusBadgeProps) {
  const isPublished = status === 'published';
  const className = isPublished ? styles.published : styles.draft;

  return (
    <span className={className}>
      {isPublished ? '公開中' : '下書き'}
    </span>
  );
}
