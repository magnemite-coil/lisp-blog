import { StatusBadge } from './StatusBadge';
import type { Post } from '../../types/Post';

interface PostTableRowProps {
  post: Post;
  onEdit: () => void;
  onDelete: () => void;
}

/**
 * 記事テーブル行コンポーネント
 *
 * テーブルの1行を表示します。
 */
export function PostTableRow({ post, onEdit, onDelete }: PostTableRowProps) {
  return (
    <div
      className="grid border-t transition-all duration-200 cursor-pointer"
      style={{
        gridTemplateColumns: '2fr 1fr 1fr 120px',
        gap: '20px',
        padding: '20px 25px',
        borderColor: 'var(--border-color)',
        borderTopWidth: '1px',
      }}
      onMouseEnter={(e) => {
        e.currentTarget.style.backgroundColor = 'var(--bg-hover)';
      }}
      onMouseLeave={(e) => {
        e.currentTarget.style.backgroundColor = 'transparent';
      }}
    >
      {/* タイトル */}
      <div
        className="font-medium"
        style={{ color: 'var(--text-primary)' }}
      >
        {post.title}
      </div>

      {/* ステータス */}
      <div>
        <StatusBadge status={post.status} />
      </div>

      {/* 更新日 */}
      <div
        style={{
          color: 'var(--text-muted)',
          fontSize: '0.9rem',
        }}
      >
        {new Date(post.updated_at).toLocaleDateString('ja-JP', {
          year: 'numeric',
          month: '2-digit',
          day: '2-digit',
        }).replace(/\//g, '/')}
      </div>

      {/* 操作ボタン */}
      <div className="flex gap-2">
        <button
          onClick={(e) => {
            e.stopPropagation();
            onEdit();
          }}
          className="border rounded transition-all duration-200 glow-cyan"
          style={{
            backgroundColor: 'transparent',
            borderColor: 'var(--neon-cyan)',
            borderWidth: '1px',
            color: 'var(--neon-cyan)',
            padding: '5px 10px',
            fontSize: '0.85rem',
            textShadow: '0 0 6px var(--neon-cyan)',
          }}
          onMouseEnter={(e) => {
            e.currentTarget.style.backgroundColor = 'rgba(54, 249, 246, 0.1)';
            e.currentTarget.classList.add('glow-cyan-hover');
            e.currentTarget.style.textShadow = '0 0 10px var(--neon-cyan)';
          }}
          onMouseLeave={(e) => {
            e.currentTarget.style.backgroundColor = 'transparent';
            e.currentTarget.classList.remove('glow-cyan-hover');
            e.currentTarget.style.textShadow = '0 0 6px var(--neon-cyan)';
          }}
        >
          編集
        </button>
        <button
          onClick={(e) => {
            e.stopPropagation();
            onDelete();
          }}
          className="border rounded transition-all duration-200"
          style={{
            backgroundColor: 'transparent',
            borderColor: '#ff6b7a',
            borderWidth: '1px',
            color: '#ff6b7a',
            padding: '5px 10px',
            fontSize: '0.85rem',
            textShadow: '0 0 8px rgba(255, 107, 122, 0.8)',
            boxShadow: '0 0 12px rgba(255, 107, 122, 0.3)',
          }}
          onMouseEnter={(e) => {
            e.currentTarget.style.backgroundColor = 'rgba(255, 107, 122, 0.1)';
            e.currentTarget.style.boxShadow = '0 0 18px rgba(255, 107, 122, 0.5)';
            e.currentTarget.style.textShadow = '0 0 12px rgba(255, 107, 122, 0.9)';
          }}
          onMouseLeave={(e) => {
            e.currentTarget.style.backgroundColor = 'transparent';
            e.currentTarget.style.boxShadow = '0 0 12px rgba(255, 107, 122, 0.3)';
            e.currentTarget.style.textShadow = '0 0 8px rgba(255, 107, 122, 0.8)';
          }}
        >
          削除
        </button>
      </div>
    </div>
  );
}
