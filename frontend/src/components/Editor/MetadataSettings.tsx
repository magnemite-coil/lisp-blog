import styles from './MetadataSettings.module.css';

/**
 * メタデータ設定コンポーネント
 *
 * 投稿のメタデータ（URLスラッグ、メタディスクリプション）を管理します。
 * Phase 3では将来実装予定のプレースホルダーとして機能します。
 * Phase 4で本格的な実装を行います。
 *
 * ✅ CSS Modules移行済み
 */
export function MetadataSettings() {
  return (
    <div className={styles.container}>
      {/* URLスラッグ（将来実装） */}
      <div className={styles.field}>
        <label className={styles.label}>URL Slug</label>
        <input
          type="text"
          className={styles.input}
          placeholder="auto-generated"
          disabled
        />
        <p className={styles.hint}>Coming soon</p>
      </div>

      {/* メタディスクリプション（将来実装） */}
      <div className={styles.field}>
        <label className={styles.label}>
          Meta Description
        </label>
        <textarea
          rows={3}
          className={styles.textarea}
          placeholder="Meta description..."
          disabled
        />
        <p className={styles.hint}>Coming soon</p>
      </div>
    </div>
  );
}
