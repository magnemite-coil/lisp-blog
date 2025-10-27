import { Link } from 'react-router-dom';

/**
 * ヘッダーコンポーネント
 *
 * Synthwave '84テーマのヘッダーを表示します。
 * ロゴ、ナビゲーションタブ、新規記事ボタンを含みます。
 */
export function Header() {

  return (
    <header
      className="flex items-center justify-between"
      style={{
        backgroundColor: 'var(--bg-secondary)',
        height: '80px',
        paddingLeft: '40px',
        paddingRight: '40px',
      }}
    >
      {/* 左側: ロゴ + ナビゲーションタブ */}
      <div className="flex items-center gap-8">
        {/* ロゴ */}
        <Link
          to="/dashboard"
          className="font-bold text-glow-yellow"
          style={{
            color: 'var(--neon-yellow)',
            fontSize: '1.8rem',
            textShadow: '0 0 10px var(--neon-yellow)',
          }}
        >
          CMS
        </Link>

        {/* ナビゲーションタブ */}
        <nav style={{ display: 'flex', gap: '5px' }}>
          <Link
            to="/dashboard"
            style={{
              padding: '10px 20px',
              color: 'var(--neon-cyan)',
              backgroundColor: 'transparent',
              borderRadius: '6px',
              fontSize: '1.1rem',
              textShadow: '0 0 6px var(--neon-cyan)',
              transition: 'all 0.2s',
            }}
            onMouseEnter={(e) => {
              e.currentTarget.style.textShadow = '0 0 8px var(--neon-cyan)';
            }}
            onMouseLeave={(e) => {
              e.currentTarget.style.textShadow = '0 0 6px var(--neon-cyan)';
            }}
          >
            検索
          </Link>
          <div
            style={{
              padding: '10px 20px',
              color: 'var(--neon-cyan)',
              backgroundColor: 'transparent',
              borderRadius: '6px',
              fontSize: '1.1rem',
              textShadow: '0 0 6px var(--neon-cyan)',
              transition: 'all 0.2s',
              cursor: 'not-allowed',
              opacity: '0.6',
            }}
            title="近日公開予定"
          >
            通知
          </div>
          <div
            style={{
              padding: '10px 20px',
              color: 'var(--neon-cyan)',
              backgroundColor: 'transparent',
              borderRadius: '6px',
              fontSize: '1.1rem',
              textShadow: '0 0 6px var(--neon-cyan)',
              transition: 'all 0.2s',
              cursor: 'not-allowed',
              opacity: '0.6',
            }}
            title="近日公開予定"
          >
            設定
          </div>
        </nav>
      </div>

      {/* 右側: 新規記事ボタン */}
      <div>
        <Link
          to="/posts/new"
          style={{
            display: 'inline-block',
            padding: '10px 20px',
            backgroundColor: 'transparent',
            border: '2px solid var(--neon-cyan)',
            borderRadius: '6px',
            color: 'var(--neon-cyan)',
            fontSize: '1rem',
            fontWeight: '500',
            textShadow: '0 0 8px var(--neon-cyan)',
            boxShadow: '0 0 10px rgba(54, 249, 246, 0.3)',
            transition: 'all 0.2s',
            textDecoration: 'none',
          }}
          onMouseEnter={(e) => {
            e.currentTarget.style.backgroundColor = 'rgba(54, 249, 246, 0.1)';
            e.currentTarget.style.boxShadow = '0 0 20px rgba(54, 249, 246, 0.5)';
            e.currentTarget.style.textShadow = '0 0 12px var(--neon-cyan)';
          }}
          onMouseLeave={(e) => {
            e.currentTarget.style.backgroundColor = 'transparent';
            e.currentTarget.style.boxShadow = '0 0 10px rgba(54, 249, 246, 0.3)';
            e.currentTarget.style.textShadow = '0 0 8px var(--neon-cyan)';
          }}
        >
          + 新規記事
        </Link>
      </div>
    </header>
  );
}
