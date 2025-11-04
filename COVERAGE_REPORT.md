# Code Coverage Report

**Generated:** 2025-11-04
**Tool:** SB-COVER (SBCL 2.5.9)

## Summary

このレポートは、SB-COVERを使用したコードカバレッジ分析の結果です。すべてのテストを実行した後のカバレッジを示しています。

## Core Source Files (src/)

### Service Layer (高カバレッジ)

| File | Expression Coverage | Branch Coverage | Status |
|------|---------------------|-----------------|--------|
| **service/auth.lisp** | **120/123 (97.6%)** | **17/18 (94.4%)** | ✅ Excellent |
| **service/oauth.lisp** | **100/103 (97.1%)** | **2/2 (100%)** | ✅ Excellent |
| **service/post.lisp** | **156/190 (82.1%)** | **20/22 (90.9%)** | ✅ Good |

### Utility Layer (良好なカバレッジ)

| File | Expression Coverage | Branch Coverage | Status |
|------|---------------------|-----------------|--------|
| **util/crypto.lisp** | **38/41 (92.7%)** | **0/0 (-)** | ✅ Excellent |
| **util/env.lisp** | **152/165 (92.1%)** | **12/14 (85.7%)** | ✅ Excellent |
| **config.lisp** | **52/57 (91.2%)** | **0/0 (-)** | ✅ Excellent |

### Middleware Layer (改善余地あり)

| File | Expression Coverage | Branch Coverage | Status |
|------|---------------------|-----------------|--------|
| **middleware/cors.lisp** | **40/47 (85.1%)** | **6/10 (60.0%)** | ⚠️ Good |
| **middleware/session.lisp** | **67/95 (70.5%)** | **0/0 (-)** | ⚠️ Fair |
| **middleware/rate-limit.lisp** | **0/239 (0.0%)** | **0/12 (0.0%)** | ❌ Not Covered |

### Handler Layer (要改善)

| File | Expression Coverage | Branch Coverage | Status |
|------|---------------------|-----------------|--------|
| **handler/post.lisp** | **43/832 (5.2%)** | **0/36 (0.0%)** | ❌ Very Low |
| **handler/auth.lisp** | **27/377 (7.2%)** | **0/4 (0.0%)** | ❌ Very Low |
| **handler/oauth.lisp** | **38/148 (25.7%)** | **2/4 (50.0%)** | ❌ Low |

### Model Layer (良好)

| File | Expression Coverage | Branch Coverage | Status |
|------|---------------------|-----------------|--------|
| **model/user.lisp** | **11/15 (73.3%)** | **0/0 (-)** | ✅ Good |
| **model/post.lisp** | **11/15 (73.3%)** | **0/0 (-)** | ✅ Good |

### その他の重要なファイル

| File | Expression Coverage | Branch Coverage | Status |
|------|---------------------|-----------------|--------|
| **util/error.lisp** | **230/314 (73.2%)** | **3/12 (25.0%)** | ⚠️ Fair |
| **util/json.lisp** | **33/45 (73.3%)** | **0/0 (-)** | ✅ Good |
| **util/conditions.lisp** | **16/20 (80.0%)** | **0/0 (-)** | ✅ Good |
| **util/oauth.lisp** | **69/99 (69.7%)** | **0/0 (-)** | ⚠️ Fair |
| **util/rate-limiter.lisp** | **128/290 (44.1%)** | **4/10 (40.0%)** | ⚠️ Low |
| **util/http-client.lisp** | **14/208 (6.7%)** | **0/10 (0.0%)** | ❌ Very Low |

### 未カバレッジ (0%)

| File | Expression Coverage | Reason |
|------|---------------------|--------|
| **main.lisp** | **0/69 (0.0%)** | サーバー起動コード（テストで実行されない） |
| **db.lisp** | **0/8 (0.0%)** | データベース接続初期化 |
| **web.lisp** | **0/242 (0.0%)** | Caveman2 ルーティング定義 |

## Test Files Coverage

テストファイル自体のカバレッジも測定されています:

### Handler Tests

| Test File | Expression Coverage | Status |
|-----------|---------------------|--------|
| **handler/error-integration-test.lisp** | **32/51 (62.7%)** | ⚠️ Fair |
| **handler/pagination-test.lisp** | **21/39 (53.8%)** | ⚠️ Fair |
| **handler/oauth-test.lisp** | **17/33 (51.5%)** | ⚠️ Fair |
| **handler/input-validation-test.lisp** | **16/46 (34.8%)** | ❌ Low |

### Middleware Tests

| Test File | Expression Coverage | Status |
|-----------|---------------------|--------|
| **middleware/cors-test.lisp** | **13/32 (40.6%)** | ⚠️ Low |

### Utility Tests

| Test File | Expression Coverage | Status |
|-----------|---------------------|--------|
| **util/env-test.lisp** | **22/55 (40.0%)** | ⚠️ Low |
| **util/rate-limiter-test.lisp** | **6/39 (15.4%)** | ❌ Very Low |

### Other Test Files

| Test File | Expression Coverage | Status |
|-----------|---------------------|--------|
| **setup.lisp** | **143/268 (53.4%)** | ⚠️ Fair |
| **fixtures.lisp** | **23/33 (69.7%)** | ✅ Good |

## Analysis & Recommendations

### ✅ 優れている領域

1. **Service Layer (ビジネスロジック)**
   - `auth.lisp`: 97.6% - 認証ロジックは十分にテストされている
   - `oauth.lisp`: 97.1% - OAuth実装も高いカバレッジ
   - `post.lisp`: 82.1% - 投稿サービスも良好

2. **Utility Layer (ユーティリティ)**
   - `crypto.lisp`: 92.7% - 暗号化関数は適切にカバー
   - `env.lisp`: 92.1% - 環境変数処理も高カバレッジ
   - `config.lisp`: 91.2% - 設定処理も良好

### ⚠️ 改善が必要な領域

1. **Handler Layer (HTTPハンドラー)**
   - **最も低いカバレッジ領域**
   - `post.lisp`: 5.2% - 832行中43行のみカバー
   - `auth.lisp`: 7.2% - 377行中27行のみカバー

   **理由**: ハンドラーはHTTPリクエスト/レスポンスに依存するため、テストが困難

   **推奨**: 統合テストまたはモックを使用したテストの追加

2. **Middleware Layer**
   - `rate-limit.lisp`: 0% - 全く実行されていない
   - `session.lisp`: 70.5% - 部分的なカバレッジ

   **推奨**: ミドルウェアの統合テストの追加

3. **Utility Layer (一部)**
   - `http-client.lisp`: 6.7% - HTTPクライアント機能が未テスト
   - `rate-limiter.lisp`: 44.1% - レート制限ロジックの半分のみカバー

   **推奨**: HTTPクライアントとレート制限の単体テストを充実

### ❌ カバーされていないファイル

以下のファイルは設計上、テストでカバーされません:

- `main.lisp`: サーバー起動コード
- `db.lisp`: データベース接続初期化
- `web.lisp`: Caveman2ルーティング定義

これらは本番環境でのみ実行されるため、カバレッジが0%でも問題ありません。

## Overall Assessment

### カバレッジレベル別の分類

- **🟢 Excellent (90%+)**: 3ファイル
- **🟡 Good (70-89%)**: 7ファイル
- **🟠 Fair (50-69%)**: 5ファイル
- **🔴 Low (10-49%)**: 3ファイル
- **⚫ Very Low (<10%)**: 4ファイル
- **⚫ Not Covered (0%)**: 3ファイル (設計上の理由)

### 次のステップ

1. **優先度 High**: Handler層の統合テストを追加
2. **優先度 High**: `rate-limit.lisp`ミドルウェアのテストを追加
3. **優先度 Medium**: `http-client.lisp`の単体テストを追加
4. **優先度 Medium**: `rate-limiter.lisp`のカバレッジを70%以上に向上
5. **優先度 Low**: エラーハンドリングのブランチカバレッジを改善

## Viewing the Full Report

詳細なHTMLレポートは以下のコマンドで開けます:

```bash
open /tmp/coverage/cover-index.html
```

または直接ブラウザで開く:

```
file:///tmp/coverage/cover-index.html
```

各ファイルをクリックすると、行ごとのカバレッジ情報（実行された行、されていない行）を確認できます。

## Legend

カバレッジステータス:
- ✅ **Excellent**: 90%以上
- ✅ **Good**: 70-89%
- ⚠️ **Fair**: 50-69%
- ⚠️ **Low**: 30-49%
- ❌ **Very Low**: 10-29%
- ❌ **Not Covered**: 0-9%
