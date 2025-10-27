import { PostTableRow } from './PostTableRow';
import type { Post } from '../../types/Post';

interface PostTableProps {
  posts: Post[];
  onEdit: (id: number) => void;
  onDelete: (id: number) => void;
}

/**
 * 記事テーブルコンポーネント
 *
 * 記事一覧をテーブル形式で表示します。
 */
export function PostTable({ posts, onEdit, onDelete }: PostTableProps) {
  return (
    <div
      style={{
        backgroundColor: 'var(--bg-secondary)',
        borderColor: 'var(--neon-cyan)',
        borderWidth: '1px',
        borderStyle: 'solid',
        borderRadius: '8px',
        overflow: 'hidden',
        boxShadow: '0 0 15px rgba(54, 249, 246, 0.2)',
      }}
    >
      {/* テーブルヘッダー */}
      <div
        style={{
          display: 'grid',
          gridTemplateColumns: '2fr 1fr 1fr 120px',
          gap: '20px',
          padding: '20px 25px',
          backgroundColor: 'var(--bg-tertiary)',
          color: 'var(--neon-cyan)',
          fontSize: '0.85rem',
          fontWeight: '600',
          textTransform: 'uppercase',
          letterSpacing: '1px',
          textShadow: '0 0 10px var(--neon-cyan)',
        }}
      >
        <div>タイトル</div>
        <div>ステータス</div>
        <div>更新日</div>
        <div>操作</div>
      </div>

      {/* テーブル行 */}
      {posts.map((post) => (
        <PostTableRow
          key={post.id}
          post={post}
          onEdit={() => onEdit(post.id)}
          onDelete={() => onDelete(post.id)}
        />
      ))}
    </div>
  );
}
