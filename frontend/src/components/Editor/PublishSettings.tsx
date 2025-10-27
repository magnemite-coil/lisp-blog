import { useAuth } from '../../hooks/useAuth';

/**
 * 公開設定コンポーネント
 *
 * 投稿の公開に関する設定を表示します。
 * - 公開日時（将来実装予定）
 * - 著者名（現在ログイン中のユーザー）
 */
export function PublishSettings() {
  const { user } = useAuth();

  return (
    <div className="space-y-3">
      {/* 公開日時（将来実装） */}
      <div>
        <label className="block text-xs text-gray-400 mb-2">
          Publish Date
        </label>
        <input
          type="datetime-local"
          className="w-full px-3 py-2 bg-gray-700 border border-gray-600 rounded-md text-gray-100 text-sm"
          disabled
        />
        <p className="text-xs text-gray-500 mt-1">Coming soon</p>
      </div>

      {/* 著者（現在は表示のみ） */}
      <div>
        <label className="block text-xs text-gray-400 mb-2">Author</label>
        <div className="px-3 py-2 bg-gray-700 border border-gray-600 rounded-md text-gray-300 text-sm">
          {user?.username || 'Unknown'}
        </div>
      </div>
    </div>
  );
}
