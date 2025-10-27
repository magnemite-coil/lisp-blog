/**
 * 組織設定コンポーネント
 *
 * 投稿のカテゴリとタグを管理します。
 * Phase 3では将来実装予定のプレースホルダーとして機能します。
 * Phase 4で本格的な実装を行います。
 */
export function OrganizationSettings() {
  return (
    <div className="space-y-3">
      {/* カテゴリ（将来実装） */}
      <div>
        <label className="block text-xs text-gray-400 mb-2">Category</label>
        <select
          className="w-full px-3 py-2 bg-gray-700 border border-gray-600 rounded-md text-gray-100 text-sm"
          disabled
        >
          <option>Uncategorized</option>
        </select>
        <p className="text-xs text-gray-500 mt-1">Coming soon</p>
      </div>

      {/* タグ（将来実装） */}
      <div>
        <label className="block text-xs text-gray-400 mb-2">Tags</label>
        <div className="px-3 py-2 bg-gray-700 border border-gray-600 rounded-md min-h-[60px]">
          <p className="text-xs text-gray-500">No tags yet</p>
        </div>
        <p className="text-xs text-gray-500 mt-1">Coming soon</p>
      </div>
    </div>
  );
}
