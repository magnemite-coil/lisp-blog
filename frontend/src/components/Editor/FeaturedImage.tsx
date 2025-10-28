import styles from './FeaturedImage.module.css';

/**
 * FeaturedImage - アイキャッチ画像コンポーネント
 *
 * 投稿のアイキャッチ画像を設定するコンポーネント。
 * Phase 4以降で画像アップロード機能を実装予定。
 *
 * ✅ CSS Modules移行済み
 */

interface FeaturedImageProps {
  /** 画像URL */
  imageUrl?: string;
  /** 画像変更時のハンドラー */
  onImageChange: (url: string) => void;
}

export function FeaturedImage({ imageUrl }: FeaturedImageProps) {
  /**
   * クリック時の処理（将来的に画像アップロードダイアログを実装）
   */
  const handleClick = () => {
    // Phase 4以降で実装: 画像アップロードダイアログ
    alert('画像アップロード機能は今後実装予定です');
  };

  return (
    <div className={styles.container}>
      <h3 className={styles.title}>
        アイキャッチ画像
      </h3>

      <div
        onClick={handleClick}
        className={styles.uploadArea}
        role="button"
        aria-label="Upload featured image"
      >
        {imageUrl ? (
          <img
            src={imageUrl}
            alt="Featured"
            className={styles.image}
          />
        ) : (
          <>
            <div className={styles.placeholder}>
              画像をアップロード
            </div>
            <div className={styles.hint}>
              推奨: 1200×630px
            </div>
          </>
        )}
      </div>
    </div>
  );
}
