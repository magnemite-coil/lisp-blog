import styles from './LoadingSpinner.module.css';

interface LoadingSpinnerProps {
  size?: 'sm' | 'md' | 'lg';
  color?: 'white' | 'blue' | 'gray' | 'cyan';
}

/**
 * ローディングスピナーコンポーネント
 *
 * @param size - スピナーのサイズ (sm: 16px, md: 24px, lg: 32px)
 * @param color - スピナーの色 (white, blue, gray, cyan)
 *
 * ✅ CSS Modules移行済み
 */
export function LoadingSpinner({ size = 'md', color = 'white' }: LoadingSpinnerProps) {
  const className = `${styles.spinner} ${styles[size]} ${styles[color]}`;

  return (
    <div
      className={className}
      role="status"
      aria-label="読み込み中"
    />
  );
}
