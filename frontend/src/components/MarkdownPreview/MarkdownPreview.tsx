import ReactMarkdown from 'react-markdown';
import { CodeBlock } from './CodeBlock';
import styles from './MarkdownPreview.module.css';

interface MarkdownPreviewProps {
  content: string | undefined;
}

/**
 * Markdownプレビューコンポーネント
 *
 * ReactMarkdownを使用してMarkdownをレンダリングし、
 * コードブロックにShikiのシンタックスハイライトを適用する。
 */
export function MarkdownPreview({ content }: MarkdownPreviewProps) {
  return (
    <div className={styles.preview}>
      <ReactMarkdown
        components={{
          code({ className, children }) {
            // インラインコードの判定（classNameがない場合はインライン）
            const isInline = !className;

            // 言語の抽出（例: language-javascript → javascript）
            const match = /language-([\w-]+)/.exec(className || '');
            let language = match ? match[1] : 'text';

            // 言語のエイリアス対応（Shikiでは common-lisp が正式名称）
            const languageMap: Record<string, string> = {
              'lisp': 'common-lisp',
              'commonlisp': 'common-lisp',
              'cl': 'common-lisp',
            };
            language = languageMap[language] || language;

            // コード内容を文字列に変換
            let codeString: string;
            if (Array.isArray(children)) {
              codeString = children.join('');
            } else if (typeof children === 'string') {
              codeString = children;
            } else {
              codeString = String(children);
            }

            // 末尾の改行のみ削除（途中の改行は保持）
            const code = codeString.replace(/\n+$/, '');

            return (
              <CodeBlock
                code={code}
                language={language}
                inline={isInline}
              />
            );
          },
        }}
      >
        {content || '*プレビューがありません*'}
      </ReactMarkdown>
    </div>
  );
}
