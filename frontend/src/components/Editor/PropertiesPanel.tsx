import { TagManager } from './TagManager';
import { FeaturedImage } from './FeaturedImage';
import styles from './PropertiesPanel.module.css';

/**
 * プロパティパネルのProps（Synthwave '84版）
 */
interface PropertiesPanelProps {
  /** タグリスト */
  tags: string[];
  /** タグ変更時のハンドラー */
  onTagsChange: (tags: string[]) => void;
  /** アイキャッチ画像URL */
  featuredImage?: string;
  /** 画像変更時のハンドラー */
  onFeaturedImageChange: (url: string) => void;
}

/**
 * プロパティパネルコンポーネント（Synthwave '84版）
 *
 * 右サイドバーに表示される投稿の設定パネル。
 * 以下のセクションを含みます：
 * - タグ管理: タグの追加・削除
 * - アイキャッチ画像: 画像のアップロード（Phase 4で実装予定）
 *
 * 注意: タグと画像はローカルステートのみで管理され、
 * バックエンドへの保存は Phase 4以降で実装予定。
 *
 * ✅ CSS Modules移行済み
 */
export function PropertiesPanel({
  tags,
  onTagsChange,
  featuredImage,
  onFeaturedImageChange,
}: PropertiesPanelProps) {
  return (
    <aside className={styles.panel}>
      {/* タグ管理 */}
      <TagManager tags={tags} onTagsChange={onTagsChange} />

      {/* アイキャッチ画像 */}
      <FeaturedImage
        imageUrl={featuredImage}
        onImageChange={onFeaturedImageChange}
      />
    </aside>
  );
}
