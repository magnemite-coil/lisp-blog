import { useState, useEffect } from 'react';
import { getRandomBackgroundImage, preloadImage } from '../utils/backgroundImages';

/**
 * 背景画像コンポーネント
 *
 * ページロード時にランダムな背景画像を表示します。
 * 画像の読み込み中はローディング状態を表示し、読み込み完了後にフェードインします。
 */
export function BackgroundImage() {
  const [imageUrl, setImageUrl] = useState<string>('');
  const [isLoaded, setIsLoaded] = useState(false);
  const [hasError, setHasError] = useState(false);

  useEffect(() => {
    const loadBackgroundImage = async () => {
      try {
        // ランダムな背景画像URLを取得
        const url = getRandomBackgroundImage();

        // 画像をプリロード
        await preloadImage(url);

        // 読み込み完了したら表示
        setImageUrl(url);
        setIsLoaded(true);
      } catch (error) {
        console.error('Failed to load background image:', error);
        setHasError(true);
      }
    };

    loadBackgroundImage();
  }, []); // 空配列: コンポーネントマウント時に1回だけ実行

  // エラー時はグラデーション背景のみ表示（フォールバック）
  if (hasError) {
    return (
      <div className="fixed inset-0 bg-gradient-to-br from-tumblr-navy to-tumblr-navy-light -z-10" />
    );
  }

  return (
    <>
      {/* グラデーション背景（フォールバック & オーバーレイ下地） */}
      <div className="fixed inset-0 bg-gradient-to-br from-tumblr-navy to-tumblr-navy-light -z-10" />

      {/* 背景画像 */}
      {imageUrl && (
        <div
          className={`fixed inset-0 bg-cover bg-center bg-no-repeat -z-10 transition-opacity duration-1000 ${
            isLoaded ? 'opacity-100' : 'opacity-0'
          }`}
          style={{
            backgroundImage: `url(${imageUrl})`,
          }}
        />
      )}

      {/* オーバーレイ（暗い半透明）- カードの可読性を確保 */}
      <div className="fixed inset-0 bg-black/40 -z-10" />
    </>
  );
}
