import { useEffect, useState } from 'react';
import type { Toast, ToastType } from '../../types/Toast';
import styles from './ToastItem.module.css';

/**
 * トーストアイテムのProps
 */
interface ToastItemProps {
  toast: Toast;
  onDismiss: (id: string) => void;
}

/**
 * トーストの種類ごとのスタイル設定（Twitter風）
 * すべて同じ水色で統一
 */
const toastIcons: Record<ToastType, string> = {
  success: '✓',
  error: '✕',
  warning: '⚠',
  info: 'ℹ',
};

/**
 * 個別のトーストアイテムコンポーネント
 *
 * ✅ CSS Modules移行済み
 */
export function ToastItem({ toast, onDismiss }: ToastItemProps) {
  const [isVisible, setIsVisible] = useState(false);
  const [isLeaving, setIsLeaving] = useState(false);

  const icon = toastIcons[toast.type];

  // マウント時にフェードイン
  useEffect(() => {
    const timer = setTimeout(() => setIsVisible(true), 10);
    return () => clearTimeout(timer);
  }, []);

  /**
   * トーストを閉じる
   */
  const handleDismiss = () => {
    setIsLeaving(true);
    // アニメーション完了後に削除
    setTimeout(() => {
      onDismiss(toast.id);
    }, 300);
  };

  const wrapperClassName = isLeaving
    ? styles.wrapperLeaving
    : isVisible
    ? styles.wrapperVisible
    : styles.wrapper;

  return (
    <div className={wrapperClassName} role="alert">
      <div className={styles.toast}>
        {/* アイコン */}
        <div className={styles.icon}>{icon}</div>

        {/* メッセージ */}
        <div className={styles.message}>{toast.message}</div>

        {/* 閉じるボタン */}
        {toast.dismissible && (
          <button
            onClick={handleDismiss}
            className={styles.closeButton}
            aria-label="閉じる"
          >
            <svg
              className={styles.closeIcon}
              xmlns="http://www.w3.org/2000/svg"
              viewBox="0 0 20 20"
              fill="currentColor"
            >
              <path
                fillRule="evenodd"
                d="M4.293 4.293a1 1 0 011.414 0L10 8.586l4.293-4.293a1 1 0 111.414 1.414L11.414 10l4.293 4.293a1 1 0 01-1.414 1.414L10 11.414l-4.293 4.293a1 1 0 01-1.414-1.414L8.586 10 4.293 5.707a1 1 0 010-1.414z"
                clipRule="evenodd"
              />
            </svg>
          </button>
        )}
      </div>
    </div>
  );
}
