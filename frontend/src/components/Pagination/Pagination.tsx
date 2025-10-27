interface PaginationProps {
  currentPage: number;
  totalPages: number;
  onPageChange: (page: number) => void;
}

/**
 * ページネーションコンポーネント
 *
 * ページ切り替え機能を提供します。
 */
export function Pagination({
  currentPage,
  totalPages,
  onPageChange,
}: PaginationProps) {
  // 表示するページ番号の配列を生成（最大5ページ）
  const getPageNumbers = () => {
    const pages: number[] = [];
    const maxVisiblePages = 5;

    if (totalPages <= maxVisiblePages) {
      // 総ページ数が5以下の場合、全て表示
      for (let i = 1; i <= totalPages; i++) {
        pages.push(i);
      }
    } else {
      // 総ページ数が5より多い場合
      let startPage = Math.max(1, currentPage - 2);
      let endPage = Math.min(totalPages, currentPage + 2);

      // 左端の調整
      if (currentPage <= 3) {
        endPage = maxVisiblePages;
      }

      // 右端の調整
      if (currentPage >= totalPages - 2) {
        startPage = totalPages - maxVisiblePages + 1;
      }

      for (let i = startPage; i <= endPage; i++) {
        pages.push(i);
      }
    }

    return pages;
  };

  const pageNumbers = getPageNumbers();

  return (
    <div className="flex justify-center items-center gap-2 mt-8">
      {/* 前へボタン */}
      <button
        onClick={() => onPageChange(currentPage - 1)}
        disabled={currentPage === 1}
        className="px-4 py-2 rounded-md text-sm transition-all duration-200 border font-medium min-w-[45px] disabled:opacity-50 disabled:cursor-not-allowed"
        style={{
          backgroundColor: 'transparent',
          borderColor: 'var(--neon-cyan)',
          color: 'var(--neon-cyan)',
        }}
        onMouseEnter={(e) => {
          if (currentPage > 1) {
            e.currentTarget.style.backgroundColor = 'rgba(54, 249, 246, 0.1)';
            e.currentTarget.classList.add('glow-cyan');
          }
        }}
        onMouseLeave={(e) => {
          e.currentTarget.style.backgroundColor = 'transparent';
          e.currentTarget.classList.remove('glow-cyan');
        }}
      >
        前へ
      </button>

      {/* ページ番号ボタン */}
      {pageNumbers.map((page) => (
        <button
          key={page}
          onClick={() => onPageChange(page)}
          className={`px-4 py-2 rounded-md text-sm transition-all duration-200 border min-w-[45px] ${
            page === currentPage ? 'text-glow-cyan' : ''
          }`}
          style={{
            backgroundColor:
              page === currentPage
                ? 'rgba(54, 249, 246, 0.2)'
                : 'transparent',
            borderColor: 'var(--neon-cyan)',
            color: 'var(--neon-cyan)',
            boxShadow:
              page === currentPage
                ? '0 0 15px rgba(54, 249, 246, 0.4)'
                : 'none',
          }}
          onMouseEnter={(e) => {
            if (page !== currentPage) {
              e.currentTarget.style.backgroundColor = 'rgba(54, 249, 246, 0.1)';
              e.currentTarget.classList.add('glow-cyan');
            }
          }}
          onMouseLeave={(e) => {
            if (page !== currentPage) {
              e.currentTarget.style.backgroundColor = 'transparent';
              e.currentTarget.classList.remove('glow-cyan');
            }
          }}
        >
          {page}
        </button>
      ))}

      {/* 次へボタン */}
      <button
        onClick={() => onPageChange(currentPage + 1)}
        disabled={currentPage === totalPages}
        className="px-4 py-2 rounded-md text-sm transition-all duration-200 border font-medium min-w-[45px] disabled:opacity-50 disabled:cursor-not-allowed"
        style={{
          backgroundColor: 'transparent',
          borderColor: 'var(--neon-cyan)',
          color: 'var(--neon-cyan)',
        }}
        onMouseEnter={(e) => {
          if (currentPage < totalPages) {
            e.currentTarget.style.backgroundColor = 'rgba(54, 249, 246, 0.1)';
            e.currentTarget.classList.add('glow-cyan');
          }
        }}
        onMouseLeave={(e) => {
          e.currentTarget.style.backgroundColor = 'transparent';
          e.currentTarget.classList.remove('glow-cyan');
        }}
      >
        次へ
      </button>
    </div>
  );
}
