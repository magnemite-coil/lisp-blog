import styles from './StatusBadge.module.css';

/**
 * ステータスバッジのProps
 */
interface StatusBadgeProps {
  /** アイコン（絵文字） */
  icon: string;
  /** ラベル（Draft, Publish など） */
  label: string;
  /** アクティブ状態（選択中） */
  active?: boolean;
  /** 無効化状態 */
  disabled?: boolean;
  /** ツールチップ（無効化時の説明など） */
  tooltip?: string;
  /** クリック時のハンドラー */
  onClick?: () => void;
}

/**
 * ステータスバッジコンポーネント
 *
 * 投稿のステータス（Draft、Publish など）を表示・選択するボタン。
 * アクティブな状態は青くハイライトされます。
 *
 * ✅ CSS Modules移行済み
 */
export function StatusBadge({
  icon,
  label,
  active,
  disabled,
  tooltip,
  onClick,
}: StatusBadgeProps) {
  return (
    <button
      type="button"
      onClick={onClick}
      disabled={disabled}
      className={active ? styles.badgeActive : styles.badge}
      title={tooltip}
    >
      <div className={styles.icon}>{icon}</div>
      <div className={styles.label}>{label}</div>
    </button>
  );
}
