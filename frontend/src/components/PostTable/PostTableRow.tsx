import { StatusBadge } from './StatusBadge';
import type { Post } from '../../types/Post';
import styles from './PostTableRow.module.css';

interface PostTableRowProps {
  post: Post;
  onEdit: () => void;
  onDelete: () => void;
}

/**
 * 記事テーブル行コンポーネント
 *
 * テーブルの1行を表示します。
 *
 * ✅ CSS Modules移行済み
 */
export function PostTableRow({ post, onEdit, onDelete }: PostTableRowProps) {
  return (
    <div className={styles.row}>
      {/* タイトル */}
      <div className={styles.titleCell}>
        {post.title}
      </div>

      {/* ステータス */}
      <div className={styles.statusCell}>
        <StatusBadge status={post.status} />
      </div>

      {/* 更新日 */}
      <div className={styles.dateCell}>
        {new Date(post.updated_at).toLocaleDateString('ja-JP', {
          year: 'numeric',
          month: '2-digit',
          day: '2-digit',
        }).replace(/\//g, '/')}
      </div>

      {/* 操作ボタン */}
      <div className={styles.actionsCell}>
        <button
          onClick={(e) => {
            e.stopPropagation();
            onEdit();
          }}
          className={styles.editButton}
        >
          編集
        </button>
        <button
          onClick={(e) => {
            e.stopPropagation();
            onDelete();
          }}
          className={styles.deleteButton}
        >
          削除
        </button>
      </div>
    </div>
  );
}
