interface StatusBadgeProps {
  status: 'draft' | 'published';
}

/**
 * ステータスバッジコンポーネント
 *
 * 投稿のステータス（公開中/下書き）を表示します。
 */
export function StatusBadge({ status }: StatusBadgeProps) {
  const isPublished = status === 'published';

  const styles = isPublished
    ? {
        backgroundColor: 'rgba(114, 241, 184, 0.2)',
        color: 'var(--neon-green)',
        borderColor: 'var(--neon-green)',
      }
    : {
        backgroundColor: 'rgba(254, 222, 93, 0.2)',
        color: 'var(--neon-yellow)',
        borderColor: 'var(--neon-yellow)',
      };

  const glowClass = isPublished ? 'glow-green' : 'glow-yellow';

  return (
    <span
      className={`inline-block px-3 py-1 rounded-full text-sm font-medium border ${glowClass}`}
      style={styles}
    >
      {isPublished ? '公開中' : '下書き'}
    </span>
  );
}
