import { useAuth } from '../../hooks/useAuth';
import styles from './PublishSettings.module.css';

/**
 * 公開設定コンポーネント
 *
 * 投稿の公開に関する設定を表示します。
 * - 公開日時（将来実装予定）
 * - 著者名（現在ログイン中のユーザー）
 *
 * ✅ CSS Modules移行済み
 */
export function PublishSettings() {
  const { user } = useAuth();

  return (
    <div className={styles.container}>
      {/* 公開日時（将来実装） */}
      <div className={styles.field}>
        <label className={styles.label}>
          Publish Date
        </label>
        <input
          type="datetime-local"
          className={styles.input}
          disabled
        />
        <p className={styles.hint}>Coming soon</p>
      </div>

      {/* 著者（現在は表示のみ） */}
      <div className={styles.field}>
        <label className={styles.label}>Author</label>
        <div className={styles.authorDisplay}>
          {user?.username || 'Unknown'}
        </div>
      </div>
    </div>
  );
}
