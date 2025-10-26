import { useMemo } from 'react';

/**
 * 文字数から読了時間を計算するカスタムフック
 *
 * 読了時間の計算基準：
 * - 1分あたり200文字と仮定
 * - 最低でも1分として表示
 *
 * @param wordCount - 文字数（useWordCountの結果を使用）
 * @returns 読了時間（分）
 */
export function useReadingTime(wordCount: number): number {
  return useMemo(() => {
    // 文字数を200で割り、切り上げ
    const minutes = Math.ceil(wordCount / 200);

    // 最低1分として表示
    return Math.max(1, minutes);
  }, [wordCount]);
}
