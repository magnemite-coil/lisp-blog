import { useShikiHighlighter } from './useShikiHighlighter';
import styles from './CodeBlock.module.css';

interface CodeBlockProps {
  code: string;
  language: string;
  inline?: boolean;
}

/**
 * コードブロックコンポーネント
 *
 * Shikiを使用してシンタックスハイライトを適用する。
 * インラインコード（`code`）とブロックコード（```code```）の両方をサポート。
 */
export function CodeBlock({ code, language, inline }: CodeBlockProps) {
  const { highlight, isLoading, error } = useShikiHighlighter();

  // インラインコードの場合
  if (inline) {
    return <code className={styles.inline}>{code}</code>;
  }

  // ローディング中はプレーンテキストで表示
  if (isLoading) {
    return (
      <pre className={styles.codeBlockLoading}>
        <code>{code}</code>
      </pre>
    );
  }

  // エラー時はプレーンテキストで表示
  if (error) {
    console.error('Shiki initialization error:', error);
    return (
      <pre className={styles.codeBlockError}>
        <code>{code}</code>
      </pre>
    );
  }

  // ハイライト処理
  const highlightedHtml = highlight(code, language);

  return (
    <div
      className={styles.codeBlock}
      dangerouslySetInnerHTML={{ __html: highlightedHtml }}
    />
  );
}
