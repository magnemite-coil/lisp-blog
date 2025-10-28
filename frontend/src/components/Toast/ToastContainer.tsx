import { useToast } from '../../contexts/ToastContext';
import { ToastItem } from './ToastItem';
import styles from './ToastContainer.module.css';

/**
 * トーストコンテナのProps
 */
interface ToastContainerProps {
  position?: 'top-right' | 'top-left' | 'bottom-right' | 'bottom-left';
}

/**
 * 位置をケバブケースからキャメルケースに変換
 */
const positionStyleMap: Record<string, string> = {
  'top-right': styles.topRight,
  'top-left': styles.topLeft,
  'bottom-right': styles.bottomRight,
  'bottom-left': styles.bottomLeft,
};

/**
 * トーストコンテナコンポーネント
 * すべてのトーストを画面上に表示します
 *
 * 使用例:
 * <ToastContainer position="top-right" />
 *
 * ✅ CSS Modules移行済み
 */
export function ToastContainer({ position = 'top-right' }: ToastContainerProps) {
  const { toasts, dismissToast } = useToast();

  if (toasts.length === 0) {
    return null;
  }

  return (
    <div
      className={positionStyleMap[position]}
      aria-live="polite"
      aria-atomic="true"
    >
      <div className={styles.list}>
        {toasts.map((toast) => (
          <ToastItem key={toast.id} toast={toast} onDismiss={dismissToast} />
        ))}
      </div>
    </div>
  );
}
