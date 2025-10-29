import { useEffect, useState, useRef } from 'react';
import { createHighlighter, type Highlighter } from 'shiki';

/**
 * Shikiシンタックスハイライターのカスタムフック
 *
 * 機能:
 * - Shikiの初期化とテーマ・言語のロード
 * - キャッシュによるパフォーマンス最適化
 * - エラーハンドリング
 */
export function useShikiHighlighter() {
  const [highlighter, setHighlighter] = useState<Highlighter | null>(null);
  const [isLoading, setIsLoading] = useState(true);
  const [error, setError] = useState<Error | null>(null);

  // キャッシュ: Map<キャッシュキー, ハイライト済みHTML>
  const cacheRef = useRef<Map<string, string>>(new Map());

  // キャッシュの最大サイズ（メモリリーク防止）
  const MAX_CACHE_SIZE = 1000;

  useEffect(() => {
    let cancelled = false;

    async function initHighlighter() {
      try {
        const instance = await createHighlighter({
          themes: ['synthwave-84'],
          langs: [
            'javascript',
            'typescript',
            'jsx',
            'tsx',
            'python',
            'go',
            'rust',
            'java',
            'c',
            'cpp',
            'csharp',
            'php',
            'ruby',
            'swift',
            'kotlin',
            'common-lisp',
            'clojure',
            'scheme',
            'html',
            'css',
            'scss',
            'json',
            'yaml',
            'markdown',
            'bash',
            'sh',
            'sql',
            'graphql',
            'dockerfile',
          ],
        });

        if (!cancelled) {
          setHighlighter(instance);
          setIsLoading(false);
        }
      } catch (err) {
        if (!cancelled) {
          setError(err as Error);
          setIsLoading(false);
        }
      }
    }

    initHighlighter();

    return () => {
      cancelled = true;
    };
  }, []);

  /**
   * コードをハイライトする関数
   *
   * @param code - ハイライトするコード
   * @param lang - 言語名
   * @returns ハイライト済みのHTML文字列
   */
  const highlight = (code: string, lang: string): string => {
    if (!highlighter) {
      // ハイライター未初期化の場合はエスケープしたプレーンテキストを返す
      return `<pre><code>${escapeHtml(code)}</code></pre>`;
    }

    // キャッシュキーの生成
    const cacheKey = `${lang}:${code}`;

    // キャッシュヒット
    if (cacheRef.current.has(cacheKey)) {
      return cacheRef.current.get(cacheKey)!;
    }

    // キャッシュサイズ制限チェック（FIFO: First In First Out）
    if (cacheRef.current.size >= MAX_CACHE_SIZE) {
      const firstKey = cacheRef.current.keys().next().value;
      if (firstKey) {
        cacheRef.current.delete(firstKey);
      }
    }

    try {
      const html = highlighter.codeToHtml(code, {
        lang,
        theme: 'synthwave-84',
      });

      // キャッシュに保存
      cacheRef.current.set(cacheKey, html);

      return html;
    } catch (err) {
      console.error(`Shiki highlighting failed for lang: ${lang}`, err);

      // エラー時はエスケープしたプレーンテキストを返す
      const fallbackHtml = `<pre><code>${escapeHtml(code)}</code></pre>`;

      // フォールバックもキャッシュに保存（同じエラーを繰り返さないため）
      cacheRef.current.set(cacheKey, fallbackHtml);

      return fallbackHtml;
    }
  };

  return { highlighter, isLoading, error, highlight };
}

/**
 * HTMLエスケープ関数（XSS対策）
 *
 * @param text - エスケープする文字列
 * @returns エスケープ済みの文字列
 */
function escapeHtml(text: string): string {
  const map: Record<string, string> = {
    '&': '&amp;',
    '<': '&lt;',
    '>': '&gt;',
    '"': '&quot;',
    "'": '&#039;',
  };
  return text.replace(/[&<>"']/g, (m) => map[m]);
}
