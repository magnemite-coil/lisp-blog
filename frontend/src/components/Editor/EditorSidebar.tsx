import { useNavigate, useLocation } from 'react-router-dom';
import styles from './EditorSidebar.module.css';

/**
 * EditorSidebar - 左サイドバーのナビゲーション
 *
 * 投稿一覧、下書き、公開済みなどへのナビゲーションを提供します。
 *
 * ✅ CSS Modules移行済み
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
      className={active ? styles.navItemActive : styles.navItem}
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
    <div className={styles.section}>
      <h3 className={styles.sectionTitle}>
        {title}
      </h3>
      <div className={styles.sectionContent}>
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
    <div className={styles.container}>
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
