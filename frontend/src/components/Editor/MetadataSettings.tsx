/**
 * メタデータ設定コンポーネント
 *
 * 投稿のメタデータ（URLスラッグ、メタディスクリプション）を管理します。
 * Phase 3では将来実装予定のプレースホルダーとして機能します。
 * Phase 4で本格的な実装を行います。
 */
export function MetadataSettings() {
  return (
    <div className="space-y-3">
      {/* URLスラッグ（将来実装） */}
      <div>
        <label className="block text-xs text-gray-400 mb-2">URL Slug</label>
        <input
          type="text"
          className="w-full px-3 py-2 bg-gray-700 border border-gray-600 rounded-md text-gray-100 text-sm"
          placeholder="auto-generated"
          disabled
        />
        <p className="text-xs text-gray-500 mt-1">Coming soon</p>
      </div>

      {/* メタディスクリプション（将来実装） */}
      <div>
        <label className="block text-xs text-gray-400 mb-2">
          Meta Description
        </label>
        <textarea
          rows={3}
          className="w-full px-3 py-2 bg-gray-700 border border-gray-600 rounded-md text-gray-100 text-sm resize-none"
          placeholder="Meta description..."
          disabled
        />
        <p className="text-xs text-gray-500 mt-1">Coming soon</p>
      </div>
    </div>
  );
}
