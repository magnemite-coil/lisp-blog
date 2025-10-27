/**
 * FeaturedImage - アイキャッチ画像コンポーネント
 *
 * 投稿のアイキャッチ画像を設定するコンポーネント。
 * Phase 4以降で画像アップロード機能を実装予定。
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
    <div className="mb-8">
      <h3
        className="text-xs uppercase tracking-wide text-synthwave-neon-cyan mb-4 font-semibold"
        style={{ textShadow: '0 0 8px #36f9f6' }}
      >
        アイキャッチ画像
      </h3>

      <div
        onClick={handleClick}
        className="w-full aspect-video bg-synthwave-bg-tertiary border-2 border-dashed border-synthwave-neon-cyan rounded-lg flex flex-col items-center justify-center cursor-pointer transition-all hover:border-synthwave-neon-cyan"
        style={{
          boxShadow: 'none',
        }}
        onMouseEnter={(e) => {
          e.currentTarget.style.boxShadow = '0 0 10px rgba(54, 249, 246, 0.3)';
        }}
        onMouseLeave={(e) => {
          e.currentTarget.style.boxShadow = 'none';
        }}
        role="button"
        aria-label="Upload featured image"
      >
        {imageUrl ? (
          <img
            src={imageUrl}
            alt="Featured"
            className="w-full h-full object-cover rounded-lg"
          />
        ) : (
          <>
            <div className="text-synthwave-text-secondary text-sm">
              画像をアップロード
            </div>
            <div className="text-synthwave-text-muted text-xs mt-1">
              推奨: 1200×630px
            </div>
          </>
        )}
      </div>
    </div>
  );
}
