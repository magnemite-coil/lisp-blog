import { useNavigate, useLocation } from 'react-router-dom';

/**
 * EditorSidebar - 左サイドバーのナビゲーション
 *
 * 投稿一覧、下書き、公開済みなどへのナビゲーションを提供します。
 */

interface NavItemProps {
  icon: string;
  label: string;
  path: string;
  active?: boolean;
  onClick: () => void;
}

function NavItem({ icon, label, active, onClick }: NavItemProps) {
  return (
    <button
      onClick={onClick}
      className={`
        w-full text-left px-3 py-2.5 rounded-md transition-all flex items-center gap-3 text-sm
        ${active
          ? 'bg-blue-600 text-white'
          : 'text-gray-300 hover:bg-gray-700 hover:text-gray-100'
        }
      `}
    >
      <span>{icon}</span>
      <span>{label}</span>
    </button>
  );
}

interface SectionProps {
  title: string;
  children: React.ReactNode;
}

function Section({ title, children }: SectionProps) {
  return (
    <div className="mb-6">
      <h3 className="text-xs uppercase tracking-wide text-gray-400 mb-3 font-semibold px-3">
        {title}
      </h3>
      <div className="space-y-1">
        {children}
      </div>
    </div>
  );
}

export function EditorSidebar() {
  const navigate = useNavigate();
  const location = useLocation();

  const isActive = (path: string) => location.pathname === path;

  return (
    <div className="p-5">
      <Section title="Content">
        <NavItem
          icon="✏️"
          label="Editor"
          path="/posts/new"
          active={isActive('/posts/new') || location.pathname.includes('/posts/') && location.pathname.includes('/edit')}
          onClick={() => {/* 現在のページに留まる */}}
        />
        <NavItem
          icon="📝"
          label="All Posts"
          path="/dashboard"
          active={isActive('/dashboard')}
          onClick={() => navigate('/dashboard')}
        />
        <NavItem
          icon="📁"
          label="Drafts"
          path="/dashboard?filter=draft"
          onClick={() => navigate('/dashboard?filter=draft')}
        />
        <NavItem
          icon="🚀"
          label="Published"
          path="/dashboard?filter=published"
          onClick={() => navigate('/dashboard?filter=published')}
        />
      </Section>

      <Section title="Settings">
        <NavItem
          icon="⚙️"
          label="Preferences"
          path="/settings"
          onClick={() => {/* 将来実装 */}}
        />
      </Section>
    </div>
  );
}
