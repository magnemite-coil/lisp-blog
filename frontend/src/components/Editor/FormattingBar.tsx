import styles from './FormattingBar.module.css';

/**
 * Markdownフォーマッティングツールバー
 *
 * Markdown記法を簡単に挿入できるボタンバーを提供します。
 * 各ボタンをクリックすると、選択中のテキストに対して
 * 対応するMarkdown記法が適用されます。
 *
 * ✅ CSS Modules移行済み
 */

export type FormatType =
  | 'bold'
  | 'italic'
  | 'h1'
  | 'h2'
  | 'h3'
  | 'link'
  | 'image'
  | 'code'
  | 'quote'
  | 'list';

interface FormattingBarProps {
  onFormat: (type: FormatType) => void;
}

export function FormattingBar({ onFormat }: FormattingBarProps) {
  return (
    <div className={styles.container}>
      {/* 太字 */}
      <button
        type="button"
        onClick={() => onFormat('bold')}
        className={styles.buttonBold}
        title="太字 (Ctrl+B)"
      >
        B
      </button>

      {/* 斜体 */}
      <button
        type="button"
        onClick={() => onFormat('italic')}
        className={styles.buttonItalic}
        title="斜体 (Ctrl+I)"
      >
        I
      </button>

      <div className={styles.divider} />

      {/* 見出し1 */}
      <button
        type="button"
        onClick={() => onFormat('h1')}
        className={styles.button}
        title="見出し1"
      >
        H1
      </button>

      {/* 見出し2 */}
      <button
        type="button"
        onClick={() => onFormat('h2')}
        className={styles.button}
        title="見出し2"
      >
        H2
      </button>

      {/* 見出し3 */}
      <button
        type="button"
        onClick={() => onFormat('h3')}
        className={styles.button}
        title="見出し3"
      >
        H3
      </button>

      <div className={styles.divider} />

      {/* リンク */}
      <button
        type="button"
        onClick={() => onFormat('link')}
        className={styles.button}
        title="リンク"
      >
        🔗
      </button>

      {/* 画像 */}
      <button
        type="button"
        onClick={() => onFormat('image')}
        className={styles.button}
        title="画像"
      >
        🖼️
      </button>

      <div className={styles.divider} />

      {/* コード */}
      <button
        type="button"
        onClick={() => onFormat('code')}
        className={styles.buttonMono}
        title="コード"
      >
        &lt;/&gt;
      </button>

      {/* 引用 */}
      <button
        type="button"
        onClick={() => onFormat('quote')}
        className={styles.button}
        title="引用"
      >
        💬
      </button>

      {/* リスト */}
      <button
        type="button"
        onClick={() => onFormat('list')}
        className={styles.button}
        title="リスト"
      >
        •
      </button>
    </div>
  );
}
