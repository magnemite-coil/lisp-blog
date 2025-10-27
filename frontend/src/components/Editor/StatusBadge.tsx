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
      className={`
        p-3 rounded-lg border-2 transition-all
        ${
          active
            ? 'border-blue-500 bg-blue-500/10'
            : 'border-gray-700 bg-gray-700/50'
        }
        ${
          disabled
            ? 'opacity-50 cursor-not-allowed'
            : 'hover:border-gray-600 cursor-pointer'
        }
      `}
      title={tooltip}
    >
      <div className="text-xl mb-1">{icon}</div>
      <div className="text-xs text-gray-400">{label}</div>
    </button>
  );
}
