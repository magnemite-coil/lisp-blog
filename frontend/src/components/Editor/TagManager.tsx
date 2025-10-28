import { useState, type KeyboardEvent } from 'react';
import styles from './TagManager.module.css';

/**
 * TagManager - タグ管理コンポーネント
 *
 * タグの追加・削除機能を提供します。
 * Enterキーでタグを追加、×ボタンでタグを削除できます。
 *
 * ✅ CSS Modules移行済み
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
    <div className={styles.container}>
      <h3 className={styles.title}>
        タグ
      </h3>

      {/* タグリスト */}
      {tags.length > 0 && (
        <div className={styles.tagList}>
          {tags.map((tag) => (
            <span key={tag} className={styles.tag}>
              {tag}
              <button
                onClick={() => removeTag(tag)}
                className={styles.removeButton}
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
        className={styles.input}
      />
    </div>
  );
}
