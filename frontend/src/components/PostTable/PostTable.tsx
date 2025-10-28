import { PostTableRow } from './PostTableRow';
import type { Post } from '../../types/Post';
import styles from './PostTable.module.css';

interface PostTableProps {
  posts: Post[];
  onEdit: (id: number) => void;
  onDelete: (id: number) => void;
}

/**
 * 記事テーブルコンポーネント
 *
 * 記事一覧をテーブル形式で表示します。
 *
 * ✅ CSS Modules移行済み
 */
export function PostTable({ posts, onEdit, onDelete }: PostTableProps) {
  return (
    <div className={styles.table}>
      {/* テーブルヘッダー */}
      <div className={styles.header}>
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
