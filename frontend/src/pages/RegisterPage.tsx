import { useState, useEffect, useRef, useCallback } from 'react';
import { useNavigate, Link } from 'react-router-dom';
import { useForm } from 'react-hook-form';
import { useAuth } from '../hooks/useAuth';
import { BackgroundImage } from '../components/BackgroundImage';
import { LoadingSpinner } from '../components/LoadingSpinner';
import type { RegisterRequest } from '../types/User';
import styles from './AuthPage.module.css';

/**
 * ユーザー登録ページ
 *
 * ✅ CSS Modules移行済み
 */
export function RegisterPage() {
  const navigate = useNavigate();
  const { register: registerUser, isAuthenticated, isLoading } = useAuth();
  const [error, setError] = useState<string>('');
  const [isSubmitting, setIsSubmitting] = useState(false);
  const [isGoogleLoading, setIsGoogleLoading] = useState(false);
  const timeoutIdRef = useRef<ReturnType<typeof setTimeout> | null>(null);

  /**
   * すでにログイン済みの場合はダッシュボードへリダイレクト
   */
  useEffect(() => {
    if (!isLoading && isAuthenticated) {
      navigate('/dashboard');
    }
  }, [isLoading, isAuthenticated, navigate]);

  /**
   * クリーンアップ: コンポーネントアンマウント時にタイマーをクリア
   */
  useEffect(() => {
    return () => {
      if (timeoutIdRef.current) {
        clearTimeout(timeoutIdRef.current);
      }
    };
  }, []);

  // React Hook Formのセットアップ
  const {
    register,
    handleSubmit,
    formState: { errors },
    watch,
    clearErrors,
  } = useForm<RegisterRequest & { passwordConfirm: string }>({
    mode: 'onBlur', // バリデーションをblurイベントで実行
  });

  // パスワード確認用にパスワードを監視
  const password = watch('password');

  /**
   * Googleログインボタンクリック処理
   */
  const handleGoogleLogin = useCallback(() => {
    setIsGoogleLoading(true);
    window.location.href = '/api/auth/google';
  }, []);

  /**
   * Escキーでエラーメッセージをクリア
   */
  useEffect(() => {
    const handleKeyDown = (e: KeyboardEvent) => {
      if (e.key === 'Escape') {
        // サーバーエラーをクリア
        if (error) {
          setError('');
        }
        // バリデーションエラーをクリア
        clearErrors();
      }
    };

    window.addEventListener('keydown', handleKeyDown);
    return () => window.removeEventListener('keydown', handleKeyDown);
  }, [error, clearErrors]);

  /**
   * 登録フォーム送信処理
   */
  const onSubmit = async (data: RegisterRequest & { passwordConfirm: string }) => {
    try {
      setError('');
      setIsSubmitting(true);

      // パスワード確認フィールドを除外
      const { passwordConfirm, ...registerData } = data;

      // ユーザー登録実行
      await registerUser(registerData);

      // 成功したらダッシュボードへリダイレクト
      navigate('/dashboard');
    } catch (err: any) {
      // エラーメッセージを表示
      const message =
        err.response?.data?.message || 'ユーザー登録に失敗しました。';
      setError(message);
    } finally {
      setIsSubmitting(false);
    }
  };

  return (
    <>
      <BackgroundImage />
      <div className={styles.container}>
        <div className={styles.cardWrapper}>
          {/* カード */}
          <div className={styles.card}>
            {/* ブランド名 */}
            <h1 className={styles.brandTitle}>MyBlog</h1>
            <p className={styles.brandSubtitle}>新しいアカウントを作成</p>

            {/* 登録フォーム */}
            <form
              className={styles.form}
              onSubmit={handleSubmit(onSubmit)}
              aria-label="ユーザー登録フォーム"
            >
              {/* ユーザー名入力 */}
              <div className={styles.formGroup}>
                <label htmlFor="username" className={styles.label}>
                  ユーザー名
                </label>
                <input
                  id="username"
                  type="text"
                  autoComplete="off"
                  className={errors.username ? styles.inputError : styles.inputNormal}
                  placeholder="ユーザー名（3-50文字）"
                  {...register('username', {
                    required: 'ユーザー名を入力してください',
                    minLength: {
                      value: 3,
                      message: 'ユーザー名は3文字以上で入力してください',
                    },
                    maxLength: {
                      value: 50,
                      message: 'ユーザー名は50文字以内で入力してください',
                    },
                    pattern: {
                      value: /^[a-zA-Z0-9_-]+$/,
                      message: 'ユーザー名は英数字、アンダースコア、ハイフンのみ使用できます',
                    },
                  })}
                />
                <div className={styles.errorContainer}>
                  {errors.username && (
                    <p className={styles.errorMessage}>
                      {errors.username.message}
                    </p>
                  )}
                </div>
              </div>

              {/* パスワード入力 */}
              <div className={styles.formGroup}>
                <label htmlFor="password" className={styles.label}>
                  パスワード
                </label>
                <input
                  id="password"
                  type="password"
                  autoComplete="off"
                  className={errors.password ? styles.inputError : styles.inputNormal}
                  placeholder="パスワード（8-100文字）"
                  {...register('password', {
                    required: 'パスワードを入力してください',
                    minLength: {
                      value: 8,
                      message: 'パスワードは8文字以上で入力してください',
                    },
                    maxLength: {
                      value: 100,
                      message: 'パスワードは100文字以内で入力してください',
                    },
                  })}
                />
                <div className={styles.errorContainer}>
                  {errors.password && (
                    <p className={styles.errorMessage}>
                      {errors.password.message}
                    </p>
                  )}
                </div>
              </div>

              {/* パスワード確認入力 */}
              <div className={styles.formGroup}>
                <label htmlFor="passwordConfirm" className={styles.label}>
                  パスワード（確認）
                </label>
                <input
                  id="passwordConfirm"
                  type="password"
                  autoComplete="off"
                  className={errors.passwordConfirm ? styles.inputError : styles.inputNormal}
                  placeholder="パスワード（確認）"
                  {...register('passwordConfirm', {
                    required: 'パスワード（確認）を入力してください',
                    validate: (value) =>
                      value === password || 'パスワードが一致しません',
                  })}
                />
                <div className={styles.errorContainer}>
                  {errors.passwordConfirm && (
                    <p className={styles.errorMessage}>
                      {errors.passwordConfirm.message}
                    </p>
                  )}
                </div>
              </div>

              {/* 登録ボタン */}
              <div className={styles.buttonContainer}>
                <button
                  type="submit"
                  disabled={isSubmitting}
                  className={styles.buttonPrimary}
                >
                  {isSubmitting ? '登録中...' : '登録'}
                </button>
              </div>
            </form>

            {/* 区切り線 */}
            <div className={styles.divider}>
              <div className={styles.dividerLine}>
                <div className={styles.dividerBorder}></div>
              </div>
              <div className={styles.dividerText}>
                <span className={styles.dividerLabel}>または</span>
              </div>
            </div>

            {/* Google OAuth 登録 */}
            <div>
              <button
                type="button"
                onClick={handleGoogleLogin}
                disabled={isGoogleLoading}
                className={styles.buttonSecondary}
              >
                {isGoogleLoading ? (
                  <>
                    <LoadingSpinner size="sm" color="white" />
                    <span className={styles.buttonText}>Googleへ移動中...</span>
                  </>
                ) : (
                  <>
                    <svg className={styles.buttonIcon} viewBox="0 0 24 24">
                      <path
                        fill="currentColor"
                        d="M22.56 12.25c0-.78-.07-1.53-.2-2.25H12v4.26h5.92c-.26 1.37-1.04 2.53-2.21 3.31v2.77h3.57c2.08-1.92 3.28-4.74 3.28-8.09z"
                      />
                      <path
                        fill="currentColor"
                        d="M12 23c2.97 0 5.46-.98 7.28-2.66l-3.57-2.77c-.98.66-2.23 1.06-3.71 1.06-2.86 0-5.29-1.93-6.16-4.53H2.18v2.84C3.99 20.53 7.7 23 12 23z"
                      />
                      <path
                        fill="currentColor"
                        d="M5.84 14.09c-.22-.66-.35-1.36-.35-2.09s.13-1.43.35-2.09V7.07H2.18C1.43 8.55 1 10.22 1 12s.43 3.45 1.18 4.93l2.85-2.22.81-.62z"
                      />
                      <path
                        fill="currentColor"
                        d="M12 5.38c1.62 0 3.06.56 4.21 1.64l3.15-3.15C17.45 2.09 14.97 1 12 1 7.7 1 3.99 3.47 2.18 7.07l3.66 2.84c.87-2.6 3.3-4.53 6.16-4.53z"
                      />
                    </svg>
                    <span className={styles.buttonText}>Googleで登録</span>
                  </>
                )}
              </button>
            </div>

            {/* リンク */}
            <div className={styles.footer}>
              <p className={styles.footerText}>
                すでにアカウントをお持ちの方は{' '}
                <Link to="/login" className={styles.footerLink}>
                  ログイン
                </Link>
              </p>
            </div>
          </div>
        </div>
      </div>
    </>
  );
}
