import { useState, type KeyboardEvent } from 'react';

/**
 * TagManager - タグ管理コンポーネント
 *
 * タグの追加・削除機能を提供します。
 * Enterキーでタグを追加、×ボタンでタグを削除できます。
 */

interface TagManagerProps {
  /** 現在のタグリスト */
  tags: string[];
  /** タグ変更時のハンドラー */
  onTagsChange: (tags: string[]) => void;
}

export function TagManager({ tags, onTagsChange }: TagManagerProps) {
  const [input, setInput] = useState('');

  /**
   * Enterキーでタグを追加
   */
  const handleKeyDown = (e: KeyboardEvent<HTMLInputElement>) => {
    if (e.key === 'Enter' && input.trim()) {
      e.preventDefault();
      // 重複チェック
      if (!tags.includes(input.trim())) {
        onTagsChange([...tags, input.trim()]);
      }
      setInput('');
    }
  };

  /**
   * タグを削除
   */
  const removeTag = (tagToRemove: string) => {
    onTagsChange(tags.filter((tag) => tag !== tagToRemove));
  };

  return (
    <div className="mb-8 pb-8 border-b border-[#34294f]">
      <h3
        className="text-xs uppercase tracking-wide text-[#36f9f6] mb-4 font-semibold"
        style={{ textShadow: '0 0 8px #36f9f6' }}
      >
        タグ
      </h3>

      {/* タグリスト */}
      {tags.length > 0 && (
        <div className="flex flex-wrap gap-2 mb-3">
          {tags.map((tag) => (
            <span
              key={tag}
              className="inline-flex items-center gap-1.5 px-3 py-1 bg-[#34294f] border border-[#72f1b8] rounded-full text-sm text-[#72f1b8]"
              style={{ boxShadow: '0 0 8px rgba(114, 241, 184, 0.3)' }}
            >
              {tag}
              <button
                onClick={() => removeTag(tag)}
                className="text-[#848bbd] hover:text-[#fe4450] font-bold transition-colors"
                aria-label={`Remove tag ${tag}`}
              >
                ×
              </button>
            </span>
          ))}
        </div>
      )}

      {/* タグ入力 */}
      <input
        type="text"
        value={input}
        onChange={(e) => setInput(e.target.value)}
        onKeyDown={handleKeyDown}
        placeholder="タグを追加 (Enterで確定)"
        className="w-full px-3 py-2 bg-[#34294f] border border-[#34294f] rounded-md text-[#c9c5bc] text-sm outline-none transition-colors"
        style={{
          boxShadow: 'none',
        }}
        onFocus={(e) => {
          e.target.style.borderColor = '#ff7edb';
          e.target.style.boxShadow = '0 0 10px rgba(255, 126, 219, 0.3)';
        }}
        onBlur={(e) => {
          e.target.style.borderColor = '#34294f';
          e.target.style.boxShadow = 'none';
        }}
      />
    </div>
  );
}
