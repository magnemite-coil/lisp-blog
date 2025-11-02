# Common Lisp Blog System

Common Lisp (SBCL)、Caveman2、Mito、PostgreSQL、Redis、React 18、TypeScript、CSS Modules + Design Tokens + 軽量ITCSSを使用したモダンなブログシステムです。

![License](https://img.shields.io/badge/license-MIT-blue.svg)
![Backend CI](https://github.com/magnemite-coil/lisp-blog/actions/workflows/ci-backend.yml/badge.svg)
![Frontend CI](https://github.com/magnemite-coil/lisp-blog/actions/workflows/ci-frontend.yml/badge.svg)
![Common Lisp](https://img.shields.io/badge/Common%20Lisp-SBCL-green.svg)
![PostgreSQL](https://img.shields.io/badge/PostgreSQL-15-blue.svg)
![React](https://img.shields.io/badge/React-18-blue.svg)
![TypeScript](https://img.shields.io/badge/TypeScript-5-blue.svg)

## 機能

- **ユーザー認証**: セキュアな登録・ログイン機能
- **Google OAuth認証**: ソーシャルログイン対応
- **ブログ投稿管理**: 完全なCRUD操作
- **下書き・公開機能**: 柔軟な投稿管理
- **ユーザー権限管理**: 自分の投稿のみ編集可能
- **レート制限**: APIエンドポイント保護（トークンバケットアルゴリズム）
- **外部APIエラーハンドリング**: 統一的なエラー処理とリトライ機能

## 技術スタック

### バックエンド
- **言語**: Common Lisp (SBCL 2.5.9)
- **フレームワーク**: Caveman2
- **ORM**: Mito
- **HTTPサーバー**: Woo
- **データベース**: PostgreSQL 15
- **セッション管理**: Redis
- **認証**: Ironclad (PBKDF2)

### フロントエンド
- **言語**: TypeScript 5
- **フレームワーク**: React 19
- **ビルドツール**: Vite
- **スタイリング**: CSS Modules + Design Tokens + 軽量ITCSS

## セットアップ

### 前提条件

- SBCL 2.5.9+
- PostgreSQL 15+
- Redis 7+
- Node.js 18+
- Quicklisp

### インストール

1. リポジトリをクローン:
```bash
git clone https://github.com/magnemite-coil/lisp-blog.git
cd lisp-blog
```

2. 環境変数の設定:
```bash
cp .env.example .env
# .envファイルを編集して必要な設定を行う
```

3. データベースのセットアップ:
```bash
createdb lisp_blog
# PostgreSQLユーザーとパスワードを設定
```

4. Redisの起動:
```bash
redis-server
```

5. バックエンドの起動:
```lisp
sbcl
* (ql:quickload :lisp-blog)
* (lisp-blog:start :port 8080)
```

6. フロントエンドのセットアップ:
```bash
cd frontend
npm install
npm run dev  # 開発モード
npm run build  # 本番ビルド
```

## レート制限

このシステムは、APIの乱用を防ぐために高度なレート制限機能を実装しています。

### 制限設定

| エンドポイント | 制限 | ウィンドウ | 識別方法 |
|-------------|------|----------|---------|
| POST /api/auth/login | 5回 | 60秒 | IPアドレス |
| POST /api/auth/register | 3回 | 300秒 | IPアドレス |
| GET /api/posts | 100回 | 60秒 | ユーザー/IP |
| POST /api/posts | 10回 | 60秒 | ユーザーID |

### レスポンスヘッダー

レート制限情報は以下のヘッダーで提供されます：

```
X-RateLimit-Limit: 100
X-RateLimit-Remaining: 45
X-RateLimit-Reset: 1699564800
```

制限超過時は `429 Too Many Requests` が返されます。

## API仕様

### 認証

- `POST /api/auth/register` - ユーザー登録
- `POST /api/auth/login` - ログイン
- `POST /api/auth/logout` - ログアウト
- `GET /api/auth/me` - 現在のユーザー情報
- `GET /api/auth/google` - Google OAuth開始
- `GET /api/auth/google/callback` - OAuth コールバック

### 投稿管理

- `GET /api/posts` - 投稿一覧取得
- `GET /api/posts/:id` - 投稿詳細取得
- `POST /api/posts` - 投稿作成
- `PUT /api/posts/:id` - 投稿更新
- `DELETE /api/posts/:id` - 投稿削除
- `PUT /api/posts/:id/publish` - 投稿公開
- `PUT /api/posts/:id/unpublish` - 下書きに戻す

## テスト

```bash
# バックエンドテスト
./run-tests.sh

# フロントエンドテスト
cd frontend
npm test
```

## デプロイメント

詳細なデプロイ手順は [DEPLOYMENT.md](DEPLOYMENT.md) を参照してください。

## ライセンス

MIT License - 詳細は [LICENSE](LICENSE) ファイルを参照してください。

## コントリビューション

プルリクエストを歓迎します！詳細は [CONTRIBUTING.md](CONTRIBUTING.md) をご覧ください。

## 開発者向け情報

詳細な開発ガイドは [CLAUDE.md](CLAUDE.md) を参照してください。
