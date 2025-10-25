/**
 * 背景画像のランダム選択ユーティリティ
 *
 * ページロード時にランダムな背景画像を取得します。
 * Unsplash APIが使えない場合は、固定のグラデーション背景にフォールバックします。
 */

/**
 * 固定の高品質画像URL（フォールバック用）
 * Unsplash APIが使えない場合にこれらの画像を使用
 */
const FALLBACK_IMAGES = [
  'https://images.unsplash.com/photo-1506905925346-21bda4d32df4?w=1920&h=1080&fit=crop',
  'https://images.unsplash.com/photo-1469474968028-56623f02e42e?w=1920&h=1080&fit=crop',
  'https://images.unsplash.com/photo-1472214103451-9374bd1c798e?w=1920&h=1080&fit=crop',
  'https://images.unsplash.com/photo-1441974231531-c6227db76b6e?w=1920&h=1080&fit=crop',
  'https://images.unsplash.com/photo-1470071459604-3b5ec3a7fe05?w=1920&h=1080&fit=crop',
];

/**
 * ページロード時にランダムな背景画像URLを生成
 *
 * 固定の画像URLから1つをランダムに選択します。
 * ページをリロードするたびに異なる画像が表示されます。
 *
 * @returns {string} 背景画像のURL
 *
 * @example
 * const imageUrl = getRandomBackgroundImage();
 * // => "https://images.unsplash.com/photo-..."
 */
export function getRandomBackgroundImage(): string {
  const randomIndex = Math.floor(Math.random() * FALLBACK_IMAGES.length);
  return FALLBACK_IMAGES[randomIndex];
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
