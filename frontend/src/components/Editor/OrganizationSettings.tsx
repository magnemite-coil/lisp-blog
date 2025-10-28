import styles from './OrganizationSettings.module.css';

/**
 * 組織設定コンポーネント
 *
 * 投稿のカテゴリとタグを管理します。
 * Phase 3では将来実装予定のプレースホルダーとして機能します。
 * Phase 4で本格的な実装を行います。
 *
 * ✅ CSS Modules移行済み
 */
export function OrganizationSettings() {
  return (
    <div className={styles.container}>
      {/* カテゴリ（将来実装） */}
      <div className={styles.field}>
        <label className={styles.label}>Category</label>
        <select className={styles.select} disabled>
          <option>Uncategorized</option>
        </select>
        <p className={styles.hint}>Coming soon</p>
      </div>

      {/* タグ（将来実装） */}
      <div className={styles.field}>
        <label className={styles.label}>Tags</label>
        <div className={styles.tagsPlaceholder}>
          <p className={styles.hint}>No tags yet</p>
        </div>
        <p className={styles.hint}>Coming soon</p>
      </div>
    </div>
  );
}
