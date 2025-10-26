import { useMemo } from 'react';

/**
 * テキストの文字数をカウントするカスタムフック
 *
 * 日本語と英語の混在テキストに対応：
 * - 英語: 単語数でカウント（スペース区切り）
 * - 日本語: 文字数でカウント（ひらがな、カタカナ、漢字）
 *
 * @param content - カウント対象のテキスト
 * @returns 文字数（単語数 + 日本語文字数）
 */
export function useWordCount(content: string | undefined): number {
  return useMemo(() => {
    if (!content || content.trim() === '') {
      return 0;
    }

    // 英語の単語数（スペースで区切られた単語）
    const words = content.trim().split(/\s+/).filter(word => word.length > 0);
    const wordCount = words.length;

    // 日本語文字数（ひらがな、カタカナ、漢字、全角記号）
    const japaneseCharsMatch = content.match(
      /[\u3000-\u303f\u3040-\u309f\u30a0-\u30ff\uff00-\uff9f\u4e00-\u9faf\u3400-\u4dbf]/g
    );
    const japaneseCharCount = japaneseCharsMatch ? japaneseCharsMatch.length : 0;

    // 英語の単語数と日本語の文字数を合算
    return wordCount + japaneseCharCount;
  }, [content]);
}
