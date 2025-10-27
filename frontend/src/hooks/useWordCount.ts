import { useMemo } from 'react';

/**
 * テキストの文字数をカウントするカスタムフック
 *
 * すべての文字（英語、日本語、スペース、記号など）を文字数としてカウントします。
 * 例: 「ab　あ　会」 → 6文字
 *
 * @param content - カウント対象のテキスト
 * @returns 文字数（スペース込み）
 */
export function useWordCount(content: string | undefined): number {
  return useMemo(() => {
    if (!content) {
      return 0;
    }

    // すべての文字をカウント（スペース込み）
    return content.length;
  }, [content]);
}
