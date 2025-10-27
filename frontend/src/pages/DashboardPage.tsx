import { useState, useEffect } from 'react';
import { useNavigate } from 'react-router-dom';
import { useAuth } from '../hooks/useAuth';
import { Header } from '../components/Header';
import { StatsGrid } from '../components/Stats/StatsGrid';
import { PostTable } from '../components/PostTable/PostTable';
import { Pagination } from '../components/Pagination/Pagination';
import { usePagination } from '../hooks/usePagination';
import * as postsApi from '../api/posts';
import type { Post } from '../types/Post';
import type { Stats } from '../types/Stats';

/**
 * ダッシュボードページ
 *
 * ログイン中のユーザーの投稿一覧を表示します。
 * Synthwave '84テーマのデザインを適用。
 */
export function DashboardPage() {
  const { user, isAuthenticated, isLoading: authLoading } = useAuth();
  const navigate = useNavigate();
  const [posts, setPosts] = useState<Post[]>([]);
  const [isLoading, setIsLoading] = useState(true);
  const [error, setError] = useState<string>('');

  // ページネーション（1ページあたり6件表示）
  const {
    currentPage,
    totalPages,
    currentItems: currentPosts,
    goToPage,
  } = usePagination(posts, 6);

  /**
   * 未ログインの場合はログインページへリダイレクト
   */
  useEffect(() => {
    if (!authLoading && !isAuthenticated) {
      navigate('/login');
    }
  }, [authLoading, isAuthenticated, navigate]);

  /**
   * 投稿一覧を取得
   */
  useEffect(() => {
    if (user) {
      fetchPosts();
    }
  }, [user]);

  /**
   * 投稿一覧を取得する関数
   */
  const fetchPosts = async () => {
    try {
      setError('');
      setIsLoading(true);
      const data = await postsApi.listPosts({ user_id: user!.id });
      setPosts(data);
    } catch (err: any) {
      console.error('投稿の取得に失敗:', err);
      setError('投稿の取得に失敗しました。');
    } finally {
      setIsLoading(false);
    }
  };

  /**
   * 投稿削除処理
   */
  const handleDelete = async (id: number) => {
    if (!window.confirm('この投稿を削除してもよろしいですか？')) {
      return;
    }

    try {
      await postsApi.deletePost(id);
      await fetchPosts();
    } catch (err: any) {
      console.error('削除に失敗:', err);
      alert('削除に失敗しました。');
    }
  };

  /**
   * 編集ページへ遷移
   */
  const handleEdit = (id: number) => {
    navigate(`/posts/${id}/edit`);
  };

  /**
   * 統計情報を計算
   */
  const stats: Stats = {
    totalPosts: posts.length,
    publishedPosts: posts.filter((p) => p.status === 'published').length,
    draftPosts: posts.filter((p) => p.status === 'draft').length,
    monthlyPosts: posts.filter((p) => {
      const createdDate = new Date(p.created_at);
      const now = new Date();
      return (
        createdDate.getMonth() === now.getMonth() &&
        createdDate.getFullYear() === now.getFullYear()
      );
    }).length,
  };

  return (
    <div
      className="min-h-screen flex flex-col"
      style={{ backgroundColor: 'var(--bg-primary)', color: 'var(--text-primary)' }}
    >
      <Header />

      <main className="flex-1 overflow-y-auto" style={{ padding: '40px' }}>
        <div style={{ maxWidth: '1200px', margin: '0 auto' }}>
          {/* 統計カード */}
          <StatsGrid stats={stats} />

          {/* セクションヘッダー */}
          <div style={{ marginBottom: '20px' }}>
            <h2
              className="text-glow-cyan"
              style={{
                color: 'var(--neon-cyan)',
                fontSize: '1.5rem',
              }}
            >
              記事一覧
            </h2>
          </div>

          {/* エラーメッセージ */}
          {error && (
            <div
              className="mb-4 rounded-md p-4"
              style={{ backgroundColor: 'rgba(254, 68, 80, 0.2)' }}
            >
              <p className="text-sm" style={{ color: 'var(--neon-orange)' }}>
                {error}
              </p>
            </div>
          )}

          {/* ローディング */}
          {isLoading ? (
            <div className="text-center py-12">
              <p style={{ color: 'var(--text-muted)' }}>読み込み中...</p>
            </div>
          ) : posts.length === 0 ? (
            <div className="text-center py-12">
              <p style={{ color: 'var(--text-muted)' }}>投稿がありません。</p>
            </div>
          ) : (
            <>
              {/* 記事テーブル */}
              <PostTable
                posts={currentPosts}
                onEdit={handleEdit}
                onDelete={handleDelete}
              />

              {/* ページネーション */}
              {totalPages > 1 && (
                <Pagination
                  currentPage={currentPage}
                  totalPages={totalPages}
                  onPageChange={goToPage}
                />
              )}
            </>
          )}
        </div>
      </main>
    </div>
  );
}
