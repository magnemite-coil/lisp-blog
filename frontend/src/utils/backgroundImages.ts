/**
 * 背景画像のランダム選択ユーティリティ
 *
 * ページロード時にランダムなアニメーションGIF背景を取得します。
 */

/**
 * アニメーションGIF背景画像のパス
 * public/assets/backgrounds/ に配置されたGIFファイル
 */
const BACKGROUND_GIFS = [
  '/assets/backgrounds/Animated-GIF-Photography1.gif',
  '/assets/backgrounds/Animated-GIF-Photography2.gif',
  '/assets/backgrounds/Animated-GIF-Photography3.gif',
  '/assets/backgrounds/Animated-GIF-Photography5.gif',
  '/assets/backgrounds/Animated-GIF-Photography6.gif',
  '/assets/backgrounds/Animated-GIF-Photography7.gif',
  '/assets/backgrounds/Animated-GIF-Photography8.gif',
  '/assets/backgrounds/Animated-GIF-Photography9.gif',
  '/assets/backgrounds/Animated-GIF-Photography11.gif',
  '/assets/backgrounds/Animated-GIF-Photography12.gif',
  '/assets/backgrounds/Animated-GIF-Photography13.gif',
  '/assets/backgrounds/Animated-GIF-Photography14.gif',
  '/assets/backgrounds/Animated-GIF-Photography15.gif',
  '/assets/backgrounds/Animated-GIF-Photography16.gif',
  '/assets/backgrounds/Animated-GIF-Photography17.gif',
  '/assets/backgrounds/Animated-GIF-Photography18.gif',
  '/assets/backgrounds/Animated-GIF-Photography19.gif',
  '/assets/backgrounds/Animated-GIF-Photography20.gif',
  '/assets/backgrounds/Animated-GIF-Photography21.gif',
  '/assets/backgrounds/Animated-GIF-Photography22.gif',
  '/assets/backgrounds/Animated-GIF-Photography23.gif',
  '/assets/backgrounds/Animated-GIF-Photography24.gif',
  '/assets/backgrounds/Animated-GIF-Photography25.gif',
  '/assets/backgrounds/Animated-GIF-Photography27.gif',
  '/assets/backgrounds/Animated-GIF-Photography28.gif',
  '/assets/backgrounds/Animated-GIF-Photography34.gif',
  '/assets/backgrounds/Animated-GIF-Photography39.gif',
  '/assets/backgrounds/Animated-GIF-Photography40.gif',
  '/assets/backgrounds/Animated-GIF-Photography42.gif',
  '/assets/backgrounds/Animated-GIF-Photography43.gif',
  '/assets/backgrounds/Animated-GIF-Photography44.gif',
  '/assets/backgrounds/Animated-GIF-Photography48.gif',
];

/**
 * ページロード時にランダムな背景画像URLを生成
 *
 * アニメーションGIFから1つをランダムに選択します。
 * ページをリロードするたびに異なるGIFが表示されます。
 *
 * @returns {string} 背景画像のURL
 *
 * @example
 * const imageUrl = getRandomBackgroundImage();
 * // => "/assets/backgrounds/Animated-GIF-Photography1.gif"
 */
export function getRandomBackgroundImage(): string {
  const randomIndex = Math.floor(Math.random() * BACKGROUND_GIFS.length);
  return BACKGROUND_GIFS[randomIndex];
}

/**
 * 画像をプリロードする
 *
 * 画像の読み込みを事前に開始し、表示時のちらつきを防ぎます。
 * Promiseを返すため、async/awaitで読み込み完了を待つことができます。
 *
 * @param {string} imageUrl - プリロードする画像のURL
 * @returns {Promise<string>} 読み込みが完了したらURLを返す
 *
 * @example
 * const imageUrl = getRandomBackgroundImage();
 * await preloadImage(imageUrl);
 * // 画像の読み込みが完了してから表示
 */
export function preloadImage(imageUrl: string): Promise<string> {
  return new Promise((resolve, reject) => {
    const img = new Image();

    img.onload = () => {
      resolve(imageUrl);
    };

    img.onerror = () => {
      reject(new Error(`Failed to load image: ${imageUrl}`));
    };

    img.src = imageUrl;
  });
}
