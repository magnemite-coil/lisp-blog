import { describe, it, expect, vi, beforeEach } from 'vitest'
import { screen, waitFor } from '@testing-library/react'
import { render } from '../../test/test-utils'
import { Header } from './Header'
import * as authApi from '../../api/auth'

vi.mock('../../api/auth')

const mockNavigate = vi.fn()
vi.mock('react-router-dom', async () => {
  const actual = await vi.importActual('react-router-dom')
  return {
    ...actual,
    useNavigate: () => mockNavigate,
  }
})

describe('Header', () => {
  beforeEach(() => {
    vi.clearAllMocks()
  })

  describe('表示要素', () => {
    it('CMSロゴが表示される', async () => {
      vi.mocked(authApi.getCurrentUser).mockResolvedValue(null)

      render(<Header />)

      await waitFor(() => {
        expect(screen.getByText('CMS')).toBeInTheDocument()
      })

      const logoLink = screen.getByRole('link', { name: 'CMS' })
      expect(logoLink).toHaveAttribute('href', '/dashboard')
    })

    it('ナビゲーションタブが表示される', async () => {
      vi.mocked(authApi.getCurrentUser).mockResolvedValue(null)

      render(<Header />)

      await waitFor(() => {
        expect(screen.getByText('検索')).toBeInTheDocument()
      })

      expect(screen.getByText('通知')).toBeInTheDocument()
      expect(screen.getByText('設定')).toBeInTheDocument()
    })

    it('新規記事ボタンが表示される', async () => {
      vi.mocked(authApi.getCurrentUser).mockResolvedValue(null)

      render(<Header />)

      await waitFor(() => {
        expect(screen.getByText('+ 新規記事')).toBeInTheDocument()
      })

      const newPostLink = screen.getByRole('link', { name: '+ 新規記事' })
      expect(newPostLink).toHaveAttribute('href', '/posts/new')
    })

    it('ログアウトボタンは表示されない', async () => {
      vi.mocked(authApi.getCurrentUser).mockResolvedValue(null)

      render(<Header />)

      await waitFor(() => {
        expect(screen.getByText('CMS')).toBeInTheDocument()
      })

      expect(screen.queryByRole('button', { name: /ログアウト/ })).not.toBeInTheDocument()
      expect(screen.queryByText(/ようこそ/)).not.toBeInTheDocument()
    })
  })
})
