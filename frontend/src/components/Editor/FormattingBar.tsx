/**
 * Markdownフォーマッティングツールバー
 *
 * Markdown記法を簡単に挿入できるボタンバーを提供します。
 * 各ボタンをクリックすると、選択中のテキストに対して
 * 対応するMarkdown記法が適用されます。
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
    <div className="flex gap-2 p-3 bg-gray-800 rounded-lg mb-5">
      {/* 太字 */}
      <button
        type="button"
        onClick={() => onFormat('bold')}
        className="format-btn px-3 py-2 text-sm font-bold text-gray-300 hover:bg-gray-700 rounded transition-colors"
        title="太字 (Ctrl+B)"
      >
        B
      </button>

      {/* 斜体 */}
      <button
        type="button"
        onClick={() => onFormat('italic')}
        className="format-btn px-3 py-2 text-sm italic text-gray-300 hover:bg-gray-700 rounded transition-colors"
        title="斜体 (Ctrl+I)"
      >
        I
      </button>

      <div className="w-px bg-gray-700" />

      {/* 見出し1 */}
      <button
        type="button"
        onClick={() => onFormat('h1')}
        className="format-btn px-3 py-2 text-sm text-gray-300 hover:bg-gray-700 rounded transition-colors"
        title="見出し1"
      >
        H1
      </button>

      {/* 見出し2 */}
      <button
        type="button"
        onClick={() => onFormat('h2')}
        className="format-btn px-3 py-2 text-sm text-gray-300 hover:bg-gray-700 rounded transition-colors"
        title="見出し2"
      >
        H2
      </button>

      {/* 見出し3 */}
      <button
        type="button"
        onClick={() => onFormat('h3')}
        className="format-btn px-3 py-2 text-sm text-gray-300 hover:bg-gray-700 rounded transition-colors"
        title="見出し3"
      >
        H3
      </button>

      <div className="w-px bg-gray-700" />

      {/* リンク */}
      <button
        type="button"
        onClick={() => onFormat('link')}
        className="format-btn px-3 py-2 text-sm text-gray-300 hover:bg-gray-700 rounded transition-colors"
        title="リンク"
      >
        🔗
      </button>

      {/* 画像 */}
      <button
        type="button"
        onClick={() => onFormat('image')}
        className="format-btn px-3 py-2 text-sm text-gray-300 hover:bg-gray-700 rounded transition-colors"
        title="画像"
      >
        🖼️
      </button>

      <div className="w-px bg-gray-700" />

      {/* コード */}
      <button
        type="button"
        onClick={() => onFormat('code')}
        className="format-btn px-3 py-2 text-sm text-gray-300 hover:bg-gray-700 rounded transition-colors font-mono"
        title="コード"
      >
        &lt;/&gt;
      </button>

      {/* 引用 */}
      <button
        type="button"
        onClick={() => onFormat('quote')}
        className="format-btn px-3 py-2 text-sm text-gray-300 hover:bg-gray-700 rounded transition-colors"
        title="引用"
      >
        💬
      </button>

      {/* リスト */}
      <button
        type="button"
        onClick={() => onFormat('list')}
        className="format-btn px-3 py-2 text-sm text-gray-300 hover:bg-gray-700 rounded transition-colors"
        title="リスト"
      >
        •
      </button>
    </div>
  );
}
