import { PropertySection } from './PropertySection';
import { StatusBadges } from './StatusBadges';
import { PublishSettings } from './PublishSettings';
import { OrganizationSettings } from './OrganizationSettings';
import { MetadataSettings } from './MetadataSettings';

/**
 * プロパティパネルのProps
 */
interface PropertiesPanelProps {
  /** 現在のステータス */
  status: 'draft' | 'published';
  /** ステータス変更時のハンドラー */
  onStatusChange: (status: 'draft' | 'published') => void;
}

/**
 * プロパティパネルコンポーネント
 *
 * 右サイドバーに表示される投稿の設定パネル。
 * 以下のセクションを含みます：
 * - Status: 投稿のステータス選択（下書き/公開）
 * - Publish Settings: 公開設定（著者、公開日時）
 * - Organization: カテゴリ・タグ管理（Phase 4で実装予定）
 * - Metadata: URLスラッグ、メタディスクリプション（Phase 4で実装予定）
 */
export function PropertiesPanel({
  status,
  onStatusChange,
}: PropertiesPanelProps) {
  return (
    <aside className="bg-gray-800 border-l border-gray-700 p-6 overflow-y-auto">
      {/* ステータス選択 */}
      <PropertySection title="Status">
        <StatusBadges currentStatus={status} onChange={onStatusChange} />
      </PropertySection>

      {/* 公開設定 */}
      <PropertySection title="Publish Settings">
        <PublishSettings />
      </PropertySection>

      {/* 組織設定 */}
      <PropertySection title="Organization">
        <OrganizationSettings />
      </PropertySection>

      {/* メタデータ設定 */}
      <PropertySection title="Metadata">
        <MetadataSettings />
      </PropertySection>
    </aside>
  );
}
