import { StatusBadge } from './StatusBadge';
import styles from './StatusBadges.module.css';

/**
 * ステータスバッジ群のProps
 */
interface StatusBadgesProps {
  /** 現在のステータス */
  currentStatus: 'draft' | 'published';
  /** ステータス変更時のハンドラー */
  onChange: (status: 'draft' | 'published') => void;
}

/**
 * ステータスバッジ群コンポーネント
 *
 * 4つのステータス（Draft、Publish、Schedule、Private）を表示します。
 * Phase 3では Draft と Publish のみが有効で、残り2つは将来実装予定です。
 *
 * ✅ CSS Modules移行済み
 */
export function StatusBadges({ currentStatus, onChange }: StatusBadgesProps) {
  return (
    <div className={styles.grid}>
      {/* 下書き */}
      <StatusBadge
        icon="📝"
        label="Draft"
        active={currentStatus === 'draft'}
        onClick={() => onChange('draft')}
      />

      {/* 公開 */}
      <StatusBadge
        icon="✅"
        label="Publish"
        active={currentStatus === 'published'}
        onClick={() => onChange('published')}
      />

      {/* 予約投稿（将来実装） */}
      <StatusBadge
        icon="⏰"
        label="Schedule"
        disabled
        tooltip="Coming soon"
      />

      {/* 非公開（将来実装） */}
      <StatusBadge icon="🔒" label="Private" disabled tooltip="Coming soon" />
    </div>
  );
}
