interface StatsCardProps {
  label: string;
  value: number;
}

/**
 * 統計カードコンポーネント
 *
 * 単一の統計情報（総記事数、公開中、下書き、今月の投稿）を表示します。
 */
export function StatsCard({ label, value }: StatsCardProps) {
  return (
    <div
      className="transition-all duration-200"
      style={{
        backgroundColor: 'var(--bg-secondary)',
        padding: '25px',
        borderRadius: '8px',
        border: '2px solid var(--neon-cyan)',
        boxShadow: '0 0 15px rgba(54, 249, 246, 0.2)',
      }}
      onMouseEnter={(e) => {
        e.currentTarget.style.boxShadow = '0 0 25px rgba(54, 249, 246, 0.4)';
      }}
      onMouseLeave={(e) => {
        e.currentTarget.style.boxShadow = '0 0 15px rgba(54, 249, 246, 0.2)';
      }}
    >
      <div
        style={{
          fontSize: '0.9rem',
          color: 'var(--neon-pink)',
          textShadow: '0 0 8px var(--neon-pink)',
          marginBottom: '10px',
        }}
      >
        {label}
      </div>
      <div
        style={{
          fontSize: '2.5rem',
          fontWeight: '700',
          color: 'var(--neon-cyan)',
          textShadow: '0 0 10px var(--neon-cyan)',
        }}
      >
        {value}
      </div>
    </div>
  );
}
