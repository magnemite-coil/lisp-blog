interface LoadingSpinnerProps {
  size?: 'sm' | 'md' | 'lg';
  color?: 'white' | 'blue' | 'gray';
}

/**
 * ローディングスピナーコンポーネント
 *
 * @param size - スピナーのサイズ (sm: 16px, md: 24px, lg: 32px)
 * @param color - スピナーの色 (white, blue, gray)
 */
export function LoadingSpinner({ size = 'md', color = 'white' }: LoadingSpinnerProps) {
  const sizeClasses = {
    sm: 'w-4 h-4',
    md: 'w-6 h-6',
    lg: 'w-8 h-8',
  };

  const colorClasses = {
    white: 'border-white',
    blue: 'border-tumblr-blue',
    gray: 'border-gray-400',
  };

  return (
    <div
      className={`${sizeClasses[size]} ${colorClasses[color]} border-2 border-t-transparent rounded-full animate-spin`}
      role="status"
      aria-label="読み込み中"
    />
  );
}
