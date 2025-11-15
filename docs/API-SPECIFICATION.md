# lisp-blog API Specification

**Version**: 1.0
**Created**: 2025-01-15
**Updated**: 2025-01-15
**Status**: Public Documentation

---

## 📋 Table of Contents

1. [Overview](#overview)
2. [Authentication](#authentication)
3. [Common Specifications](#common-specifications)
4. [API Endpoints](#api-endpoints)
   - [Authentication API](#authentication-api)
   - [OAuth API](#oauth-api)
   - [Profile API](#profile-api)
   - [Avatar API](#avatar-api)
   - [Post API](#post-api)
5. [Usage Examples](#usage-examples)
6. [Appendix](#appendix)

---

## 📋 Overview

### Project Description

lisp-blog is a multi-user blog system built with Common Lisp (SBCL), Caveman2, Mito ORM, PostgreSQL, Redis, and React 19.

**Key Features**:
- User authentication (password-based and Google OAuth)
- Post management with draft/published status
- User profiles with avatar support (AWS S3 presigned URLs)
- Rate limiting and CSRF protection
- RESTful JSON API

### Base URL

**Development Environment**:
```
http://localhost:8080
```

**Production Environment**:
```
https://your-domain.com
```

### Technology Stack

| Component | Technology |
|-----------|------------|
| Backend | SBCL 2.5.9, Caveman2, Woo |
| ORM | Mito |
| Database | PostgreSQL 15 |
| Session Store | Redis 6+ |
| JSON Library | Jonathan |
| Security | Ironclad (PBKDF2, CSRF tokens) |
| File Storage | AWS S3 (presigned URLs) |
| Frontend | React 19, Vite, TypeScript |

### API Versioning

This API does not use URL versioning. Breaking changes will be documented in the CHANGELOG.

---

## 🔐 Authentication

### Session-Based Authentication

This API uses **cookie-based session authentication** with Redis as the session store.

**Session Cookie Specification**:
- **Cookie Name**: `session_id`
- **HttpOnly**: `true` (prevents JavaScript access)
- **SameSite**: `Lax` (CSRF protection)
- **Max-Age**: 604800 seconds (7 days)
- **Secure**: `true` (production only, requires HTTPS)
- **Path**: `/`

**Example Set-Cookie Header**:
```
Set-Cookie: session_id=xK8vP2mN9qR5wT7yU1bE3fH6jL4sD9aG; Path=/; HttpOnly; SameSite=Lax; Max-Age=604800
```

### CSRF Protection

All state-changing requests (POST, PUT, DELETE, PATCH) require **CSRF token validation** using the Double Submit Cookie pattern.

**CSRF Token Specification**:
- **Cookie Name**: `csrf_token`
- **Header Name**: `X-CSRF-Token`
- **Token Format**: 32-character hexadecimal string (128-bit random)
- **Max-Age**: 86400 seconds (24 hours)
- **HttpOnly**: `false` (must be readable by JavaScript)

**How to Obtain CSRF Token**:
1. Make any GET request to the API
2. Extract `csrf_token` from the response cookie
3. Include it in the `X-CSRF-Token` header for POST/PUT/DELETE requests

**Example**:
```bash
# Step 1: Get CSRF token
curl -c cookies.txt http://localhost:8080/api/auth/me

# Step 2: Extract token from cookies.txt
# csrf_token	abc123...

# Step 3: Include in POST request
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -H "Content-Type: application/json" \
  -X POST http://localhost:8080/api/auth/logout
```

### Authentication Required Endpoints

The following endpoints require authentication (valid session cookie):

| Method | Endpoint | Description |
|--------|----------|-------------|
| POST | `/api/auth/logout` | Logout |
| GET | `/api/auth/me` | Get current user info |
| GET | `/api/user/profile` | Get user profile |
| PUT | `/api/user/profile` | Update user profile |
| POST | `/api/user/avatar` | Upload avatar |
| DELETE | `/api/user/avatar` | Delete avatar |
| POST | `/api/posts` | Create post |
| GET | `/api/posts` (with status=draft) | Get drafts |
| GET | `/api/posts` (without status) | Get all user posts |
| GET | `/api/posts/:id` (draft only) | Get draft post |
| PUT | `/api/posts/:id` | Update post |
| DELETE | `/api/posts/:id` | Delete post |
| PUT | `/api/posts/:id/publish` | Publish draft |
| PUT | `/api/posts/:id/unpublish` | Unpublish post |

---

## 📊 Common Specifications

### Request Headers

**Required for All Requests**:
```
Content-Type: application/json
```

**Required for State-Changing Requests** (POST/PUT/DELETE):
```
X-CSRF-Token: <token>
Cookie: csrf_token=<token>; session_id=<session_id>
```

**Optional**:
```
Accept: application/json
```

### Response Format

All API responses follow a consistent JSON format.

#### Success Response

**Format**:
```json
{
  "success": true,
  "data": <response_data>
}
```

**With Optional Message**:
```json
{
  "success": true,
  "data": <response_data>,
  "message": "Operation successful"
}
```

**With Pagination**:
```json
{
  "success": true,
  "data": [<items>],
  "pagination": {
    "page": 1,
    "per_page": 6,
    "total": 42,
    "total_pages": 7
  }
}
```

#### Error Response (Simple)

**Format**:
```json
{
  "success": false,
  "error": "Error message"
}
```

#### Error Response (Structured)

**Format**:
```json
{
  "success": false,
  "error": {
    "code": "ERROR_CODE",
    "message": "Human-readable error message",
    "error_id": "err_a7k3m9sd"
  }
}
```

**With Field Information** (validation errors):
```json
{
  "success": false,
  "error": {
    "code": "VALIDATION_ERROR",
    "message": "Invalid field value",
    "field": "username",
    "error_id": "err_x2y5z8w1"
  }
}
```

**With Details**:
```json
{
  "success": false,
  "error": {
    "code": "RESOURCE_NOT_FOUND",
    "message": "Post not found",
    "error_id": "err_p9q3r7s4",
    "details": {
      "resource_type": "post",
      "resource_id": 123
    }
  }
}
```

### HTTP Status Codes

| Code | Description | Usage |
|------|-------------|-------|
| 200 | OK | Successful GET/PUT/DELETE request |
| 201 | Created | Successful POST request (resource created) |
| 400 | Bad Request | Invalid request parameters |
| 401 | Unauthorized | Authentication required or invalid credentials |
| 403 | Forbidden | CSRF token invalid or permission denied |
| 404 | Not Found | Resource not found |
| 409 | Conflict | Resource already exists |
| 413 | Payload Too Large | Request body exceeds size limit |
| 429 | Too Many Requests | Rate limit exceeded |
| 500 | Internal Server Error | Unexpected server error |
| 503 | Service Unavailable | Service temporarily unavailable |
| 504 | Gateway Timeout | Request timeout |

### Error Codes

| Code | HTTP Status | Description |
|------|-------------|-------------|
| `VALIDATION_ERROR` | 400 | Request validation failed |
| `AUTH_REQUIRED` | 401 | Authentication required |
| `AUTH_INVALID_CREDENTIALS` | 401 | Invalid username or password |
| `AUTH_SESSION_EXPIRED` | 401 | Session expired |
| `AUTH_PERMISSION_DENIED` | 403 | Permission denied |
| `CSRF_TOKEN_INVALID` | 403 | CSRF token is invalid or missing |
| `RESOURCE_NOT_FOUND` | 404 | Resource not found |
| `RESOURCE_ALREADY_EXISTS` | 409 | Resource already exists |
| `RESOURCE_CONFLICT` | 409 | Resource conflict |
| `PAYLOAD_TOO_LARGE` | 413 | Request body exceeds size limit |
| `RATE_LIMIT_EXCEEDED` | 429 | Rate limit exceeded |
| `UNAUTHORIZED` | 401 | Login required (avatar API) |
| `MISSING_FILE` | 400 | File not provided (avatar upload) |
| `UPLOAD_FAILED` | 500 | Failed to upload file |
| `DELETE_FAILED` | 500 | Failed to delete file |
| `NO_AVATAR` | 404 | No avatar to delete |
| `SYSTEM_DATABASE_ERROR` | 500 | Database error |
| `SYSTEM_TIMEOUT` | 504 | Request timeout |
| `SYSTEM_INTERNAL_ERROR` | 500 | Internal server error |

### Pagination

Pagination is supported on certain endpoints (e.g., `GET /api/posts`).

**Query Parameters**:
- `page`: Page number (default: 1)
- `per_page`: Items per page (default: 6, max: 100)

**Response Format**:
```json
{
  "success": true,
  "data": [<items>],
  "pagination": {
    "page": 1,
    "per_page": 6,
    "total": 42,
    "total_pages": 7
  }
}
```

**Example**:
```bash
GET /api/posts?page=2&per_page=10
```

### Rate Limiting

Rate limits are enforced per endpoint to prevent abuse.

**Limit Enforcement**:
- Limits are tracked per IP address or user ID
- Exceeded limits return `429 Too Many Requests`
- Rate limit information is included in response headers

**Response Headers**:
```
X-RateLimit-Limit: 100
X-RateLimit-Remaining: 95
X-RateLimit-Reset: 1642345678
Retry-After: 60
```

**Rate Limits by Endpoint**:

| Endpoint | Limit | Window | Identifier |
|----------|-------|--------|------------|
| POST /api/auth/login | 5 requests | 1 minute | IP address |
| POST /api/auth/register | 3 requests | 5 minutes | IP address |
| POST /api/auth/logout | 10 requests | 1 minute | User ID |
| GET /api/auth/google | 10 requests | 1 minute | IP address |
| POST /api/posts | 10 requests | 1 minute | User ID |
| PUT /api/posts/:id | 20 requests | 1 minute | User ID |
| DELETE /api/posts/:id | 10 requests | 1 minute | User ID |
| POST /api/user/avatar | 10 requests | 1 hour | User ID |
| DELETE /api/user/avatar | 5 requests | 1 hour | User ID |
| GET /api/user/profile | 30 requests | 1 minute | Any |
| PUT /api/user/profile | 5 requests | 1 minute | User ID |
| GET /api/posts | 100 requests | 1 minute | Any |
| GET /api/posts/:id | 200 requests | 1 minute | Any |

### CORS Configuration

**Allowed Origin** (development):
```
http://localhost:5173
```

**Allowed Methods**:
```
GET, POST, PUT, DELETE, OPTIONS
```

**Allowed Headers**:
```
Content-Type, Authorization, X-CSRF-Token
```

**Credentials**:
```
true
```

---

## 🛣️ API Endpoints

### Authentication API

#### POST /api/auth/register

**Description**: Register a new user account

**Authentication**: Not required

**Rate Limit**: 3 requests / 5 minutes (per IP address)

**Request Body**:
```json
{
  "username": "testuser",
  "password": "password123"
}
```

**Validation Rules**:
- `username`: Required, 3-50 characters, alphanumeric and underscores
- `password`: Required, minimum 8 characters

**Response (201 Created)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "username": "testuser",
    "created_at": "2025-01-15T12:34:56"
  }
}
```

**Response Headers**:
```
Set-Cookie: session_id=xK8vP2mN9qR5wT7yU1bE3fH6jL4sD9aG; Path=/; HttpOnly; SameSite=Lax; Max-Age=604800
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 400 | `VALIDATION_ERROR` | Username or password is missing/invalid |
| 409 | `RESOURCE_ALREADY_EXISTS` | Username already exists |

**Example**:
```bash
curl -X POST http://localhost:8080/api/auth/register \
  -H "Content-Type: application/json" \
  -d '{"username":"testuser","password":"password123"}'
```

---

#### POST /api/auth/login

**Description**: Login with username and password

**Authentication**: Not required

**Rate Limit**: 5 requests / 1 minute (per IP address)

**Request Body**:
```json
{
  "username": "testuser",
  "password": "password123"
}
```

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "username": "testuser",
    "created_at": "2025-01-15T12:34:56"
  }
}
```

**Response Headers**:
```
Set-Cookie: session_id=xK8vP2mN9qR5wT7yU1bE3fH6jL4sD9aG; Path=/; HttpOnly; SameSite=Lax; Max-Age=604800
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 400 | `VALIDATION_ERROR` | Username or password is missing |
| 401 | `AUTH_INVALID_CREDENTIALS` | Invalid username or password |

**Example**:
```bash
curl -c cookies.txt \
  -X POST http://localhost:8080/api/auth/login \
  -H "Content-Type: application/json" \
  -d '{"username":"testuser","password":"password123"}'
```

---

#### POST /api/auth/logout

**Description**: Logout and invalidate session

**Authentication**: Required

**Rate Limit**: 10 requests / 1 minute (per user)

**Request Body**: None

**Response (200 OK)**:
```json
{
  "success": true,
  "message": "Logged out successfully"
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 401 | `AUTH_REQUIRED` | Not authenticated |
| 403 | `CSRF_TOKEN_INVALID` | CSRF token is invalid or missing |

**Example**:
```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -X POST http://localhost:8080/api/auth/logout
```

---

#### GET /api/auth/me

**Description**: Get current authenticated user information

**Authentication**: Required

**Rate Limit**: None (session validation only)

**Request Body**: None

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "username": "testuser",
    "created_at": "2025-01-15T12:34:56"
  }
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 401 | `AUTH_REQUIRED` | Not authenticated |
| 401 | `AUTH_SESSION_EXPIRED` | Session expired or invalid |

**Example**:
```bash
curl -b cookies.txt http://localhost:8080/api/auth/me
```

---

### OAuth API

#### GET /api/auth/google

**Description**: Initiate Google OAuth authentication flow

**Authentication**: Not required

**Rate Limit**: 10 requests / 1 minute (per IP address)

**Request Parameters**: None

**Response**: 302 Redirect to Google OAuth consent page

**Response Headers**:
```
Location: https://accounts.google.com/o/oauth2/v2/auth?client_id=...&redirect_uri=...&state=...
```

**Example**:
```bash
curl -L http://localhost:8080/api/auth/google
```

---

#### GET /api/auth/google/callback

**Description**: Google OAuth callback handler

**Authentication**: Not required

**Rate Limit**: 10 requests / 1 minute (per IP address)

**Query Parameters**:
- `code`: Authorization code from Google
- `state`: CSRF state parameter
- `error`: Error code (if authentication failed)

**Response (Success)**: 302 Redirect to `/dashboard`

**Response Headers**:
```
Location: /dashboard
Set-Cookie: session_id=xK8vP2mN9qR5wT7yU1bE3fH6jL4sD9aG; Path=/; HttpOnly; SameSite=Lax; Max-Age=604800
```

**Response (Error)**: 302 Redirect to `/login?error=<error_code>`

**Error Codes**:
- `access_denied`: User denied access
- `csrf_error`: CSRF validation failed
- `auth_error`: Authentication processing error

**Example**:
```
GET /api/auth/google/callback?code=4/0AY0e-...&state=abc123...
```

---

### Profile API

#### GET /api/user/profile

**Description**: Get current user's profile information

**Authentication**: Required

**Rate Limit**: 30 requests / 1 minute

**Request Body**: None

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "username": "testuser",
    "display_name": "Test User",
    "bio": "This is my bio",
    "avatar_url": "https://bucket.s3.amazonaws.com/avatar/1/...?X-Amz-Signature=...",
    "avatar_updated_at": "2025-01-15T12:34:56",
    "twitter_url": "https://twitter.com/testuser",
    "github_url": "https://github.com/testuser",
    "website_url": "https://example.com",
    "created_at": "2025-01-10T10:00:00",
    "updated_at": "2025-01-15T12:34:56"
  }
}
```

**Field Descriptions**:
- `avatar_url`: Presigned S3 URL (valid for 15 minutes), `null` if no avatar
- `avatar_updated_at`: Timestamp of last avatar update, `null` if no avatar
- All social URLs are optional and may be `null`

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 401 | `AUTH_REQUIRED` | Not authenticated |
| 401 | `AUTH_SESSION_EXPIRED` | Session expired |

**Example**:
```bash
curl -b cookies.txt http://localhost:8080/api/user/profile
```

---

#### PUT /api/user/profile

**Description**: Update current user's profile information

**Authentication**: Required

**Rate Limit**: 5 requests / 1 minute (per user)

**Note**: Avatar images are managed via the dedicated Avatar API (`POST /api/user/avatar`)

**Request Body**:
```json
{
  "display_name": "New Display Name",
  "bio": "Updated bio text (max 500 characters)",
  "twitter_url": "https://twitter.com/newhandle",
  "github_url": "https://github.com/newuser",
  "website_url": "https://newsite.com"
}
```

**All fields are optional**. Only provided fields will be updated.

**Validation Rules**:
- `display_name`: Maximum 100 characters
- `bio`: Maximum 500 characters
- `twitter_url`: Valid URL format
- `github_url`: Valid URL format
- `website_url`: Valid URL format

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "username": "testuser",
    "display_name": "New Display Name",
    "bio": "Updated bio text",
    "avatar_url": "https://bucket.s3.amazonaws.com/avatar/1/...?X-Amz-Signature=...",
    "avatar_updated_at": "2025-01-15T12:34:56",
    "twitter_url": "https://twitter.com/newhandle",
    "github_url": "https://github.com/newuser",
    "website_url": "https://newsite.com",
    "created_at": "2025-01-10T10:00:00",
    "updated_at": "2025-01-15T14:20:30"
  }
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 400 | `VALIDATION_ERROR` | Invalid field value |
| 401 | `AUTH_REQUIRED` | Not authenticated |
| 403 | `CSRF_TOKEN_INVALID` | CSRF token invalid |

**Example**:
```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -H "Content-Type: application/json" \
  -X PUT http://localhost:8080/api/user/profile \
  -d '{"display_name":"New Name","bio":"Updated bio"}'
```

---

### Avatar API

#### POST /api/user/avatar

**Description**: Upload user avatar image to AWS S3

**Authentication**: Required

**Rate Limit**: 10 requests / 1 hour (per user)

**Content-Type**: `multipart/form-data`

**Request Body**:
```
avatar: <image file>
```

**File Requirements**:
- **Accepted formats**: JPEG, PNG, GIF
- **Maximum size**: 5 MB
- **File validation**: Magic byte verification (prevents file type spoofing)

**Security**:
- **Layer 1**: Content-Length header validation (pre-upload)
- **Layer 2**: Actual file size validation (post-upload)
- **CSRF protection**: Double Submit Cookie pattern
- **Storage**: AWS S3 private bucket with server-side encryption (AES-256)

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "avatar_url": "https://bucket.s3.amazonaws.com/avatar/1/2025-01-15-abc123.jpg?X-Amz-Algorithm=...&X-Amz-Signature=...&X-Amz-Expires=900",
    "message": "Avatar uploaded successfully"
  }
}
```

**Response Details**:
- `avatar_url`: Presigned S3 URL (valid for 15 minutes)
- S3 object key format: `avatar/{user_id}/{date}-{uuid}.{ext}`

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 400 | `MISSING_FILE` | Avatar file not provided |
| 400 | `VALIDATION_ERROR` | File validation failed (size, type, magic bytes) |
| 401 | `UNAUTHORIZED` | Not authenticated |
| 403 | `CSRF_TOKEN_INVALID` | CSRF token invalid |
| 413 | `PAYLOAD_TOO_LARGE` | File size exceeds 5 MB |
| 429 | `RATE_LIMIT_EXCEEDED` | Upload limit exceeded (10/hour) |
| 500 | `UPLOAD_FAILED` | S3 upload failed |

**Example**:
```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -F "avatar=@/path/to/image.jpg" \
  http://localhost:8080/api/user/avatar
```

---

#### DELETE /api/user/avatar

**Description**: Delete user avatar image from AWS S3

**Authentication**: Required

**Rate Limit**: 5 requests / 1 hour (per user)

**Request Body**: None

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "message": "Avatar deleted successfully"
  }
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 401 | `UNAUTHORIZED` | Not authenticated |
| 403 | `CSRF_TOKEN_INVALID` | CSRF token invalid |
| 404 | `NO_AVATAR` | No avatar to delete |
| 429 | `RATE_LIMIT_EXCEEDED` | Delete limit exceeded (5/hour) |
| 500 | `DELETE_FAILED` | S3 deletion failed |

**Example**:
```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -X DELETE http://localhost:8080/api/user/avatar
```

---

### Post API

#### POST /api/posts

**Description**: Create a new blog post (draft or published)

**Authentication**: Required

**Rate Limit**: 10 requests / 1 minute (per user)

**Request Body**:
```json
{
  "title": "My First Post",
  "content": "This is the content of my post.",
  "status": "draft"
}
```

**Request Fields**:
- `title`: Required, maximum 255 characters
- `content`: Required, text content (no maximum)
- `status`: Optional, either `"draft"` or `"published"` (default: `"draft"`)

**Response (201 Created)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "user_id": 1,
    "title": "My First Post",
    "content": "This is the content of my post.",
    "status": "draft",
    "created_at": "2025-01-15T12:34:56",
    "updated_at": "2025-01-15T12:34:56"
  }
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 400 | `VALIDATION_ERROR` | Title or content is missing |
| 401 | `AUTH_REQUIRED` | Not authenticated |
| 403 | `CSRF_TOKEN_INVALID` | CSRF token invalid |

**Example**:
```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -H "Content-Type: application/json" \
  -X POST http://localhost:8080/api/posts \
  -d '{"title":"My Post","content":"Content here","status":"draft"}'
```

---

#### GET /api/posts

**Description**: Get list of posts (with filtering and pagination support)

**Authentication**:
- Not required for `?status=published`
- Required for `?status=draft` or no status parameter

**Rate Limit**: 100 requests / 1 minute

**Query Parameters**:
- `status`: Filter by status (`"published"` | `"draft"` | omit for all user posts)
- `page`: Page number (default: 1)
- `per_page`: Items per page (default: 6, max: 100)

**Behavior by Status**:

| Status Parameter | Authentication | Returns | Pagination |
|------------------|----------------|---------|------------|
| `published` | Not required | All published posts from all users | No |
| `draft` | Required | Current user's drafts only | No |
| Omitted | Required | Current user's all posts | Yes |

**Response (200 OK) - Published Posts**:
```json
{
  "success": true,
  "data": [
    {
      "id": 1,
      "user_id": 1,
      "username": "testuser",
      "title": "Published Post",
      "content": "Content here",
      "status": "published",
      "created_at": "2025-01-15T12:34:56",
      "updated_at": "2025-01-15T12:34:56"
    }
  ]
}
```

**Response (200 OK) - User Posts with Pagination**:
```json
{
  "success": true,
  "data": [
    {
      "id": 2,
      "user_id": 1,
      "username": "testuser",
      "title": "My Post",
      "content": "Content",
      "status": "draft",
      "created_at": "2025-01-15T13:00:00",
      "updated_at": "2025-01-15T13:00:00"
    }
  ],
  "pagination": {
    "page": 1,
    "per_page": 6,
    "total": 12,
    "total_pages": 2
  }
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 400 | `VALIDATION_ERROR` | Invalid pagination parameters |
| 401 | `AUTH_REQUIRED` | Authentication required for drafts/all posts |

**Examples**:
```bash
# Get all published posts (no auth required)
curl http://localhost:8080/api/posts?status=published

# Get current user's drafts (auth required)
curl -b cookies.txt http://localhost:8080/api/posts?status=draft

# Get current user's all posts with pagination (auth required)
curl -b cookies.txt "http://localhost:8080/api/posts?page=1&per_page=10"
```

---

#### GET /api/posts/:id

**Description**: Get a single post by ID

**Authentication**:
- Not required for published posts
- Required for draft posts (must be post owner)

**Rate Limit**: 200 requests / 1 minute

**Path Parameters**:
- `id`: Post ID (integer)

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "user_id": 1,
    "username": "testuser",
    "title": "My Post",
    "content": "Full content here...",
    "status": "published",
    "created_at": "2025-01-15T12:34:56",
    "updated_at": "2025-01-15T12:34:56"
  }
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 401 | `AUTH_REQUIRED` | Authentication required (draft post) |
| 403 | `AUTH_PERMISSION_DENIED` | Not the post owner (draft post) |
| 404 | `RESOURCE_NOT_FOUND` | Post not found |

**Example**:
```bash
curl http://localhost:8080/api/posts/1
```

---

#### PUT /api/posts/:id

**Description**: Update an existing post

**Authentication**: Required (must be post owner)

**Rate Limit**: 20 requests / 1 minute (per user)

**Path Parameters**:
- `id`: Post ID (integer)

**Request Body**:
```json
{
  "title": "Updated Title",
  "content": "Updated content",
  "status": "published"
}
```

**Request Fields**:
- `title`: Required, maximum 255 characters
- `content`: Required
- `status`: Optional, either `"draft"` or `"published"`

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "user_id": 1,
    "title": "Updated Title",
    "content": "Updated content",
    "status": "published",
    "created_at": "2025-01-15T12:34:56",
    "updated_at": "2025-01-15T14:20:30"
  }
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 400 | `VALIDATION_ERROR` | Title or content is missing |
| 401 | `AUTH_REQUIRED` | Not authenticated |
| 403 | `CSRF_TOKEN_INVALID` | CSRF token invalid |
| 403 | `AUTH_PERMISSION_DENIED` | Not the post owner |
| 404 | `RESOURCE_NOT_FOUND` | Post not found |

**Example**:
```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -H "Content-Type: application/json" \
  -X PUT http://localhost:8080/api/posts/1 \
  -d '{"title":"New Title","content":"New content","status":"published"}'
```

---

#### DELETE /api/posts/:id

**Description**: Delete a post

**Authentication**: Required (must be post owner)

**Rate Limit**: 10 requests / 1 minute (per user)

**Path Parameters**:
- `id`: Post ID (integer)

**Request Body**: None

**Response (200 OK)**:
```json
{
  "success": true,
  "message": "Post deleted successfully"
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 401 | `AUTH_REQUIRED` | Not authenticated |
| 403 | `CSRF_TOKEN_INVALID` | CSRF token invalid |
| 403 | `AUTH_PERMISSION_DENIED` | Not the post owner |
| 404 | `RESOURCE_NOT_FOUND` | Post not found |

**Example**:
```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -X DELETE http://localhost:8080/api/posts/1
```

---

#### PUT /api/posts/:id/publish

**Description**: Publish a draft post

**Authentication**: Required (must be post owner)

**Rate Limit**: 20 requests / 1 minute (per user)

**Path Parameters**:
- `id`: Post ID (integer)

**Request Body**: None

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "user_id": 1,
    "title": "My Post",
    "content": "Content",
    "status": "published",
    "created_at": "2025-01-15T12:34:56",
    "updated_at": "2025-01-15T14:30:00"
  }
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 400 | `VALIDATION_ERROR` | Post is already published |
| 401 | `AUTH_REQUIRED` | Not authenticated |
| 403 | `CSRF_TOKEN_INVALID` | CSRF token invalid |
| 403 | `AUTH_PERMISSION_DENIED` | Not the post owner |
| 404 | `RESOURCE_NOT_FOUND` | Post not found |

**Example**:
```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -X PUT http://localhost:8080/api/posts/1/publish
```

---

#### PUT /api/posts/:id/unpublish

**Description**: Unpublish a post (revert to draft status)

**Authentication**: Required (must be post owner)

**Rate Limit**: 20 requests / 1 minute (per user)

**Path Parameters**:
- `id`: Post ID (integer)

**Request Body**: None

**Response (200 OK)**:
```json
{
  "success": true,
  "data": {
    "id": 1,
    "user_id": 1,
    "title": "My Post",
    "content": "Content",
    "status": "draft",
    "created_at": "2025-01-15T12:34:56",
    "updated_at": "2025-01-15T14:35:00"
  }
}
```

**Error Responses**:

| Status | Code | Description |
|--------|------|-------------|
| 400 | `VALIDATION_ERROR` | Post is already a draft |
| 401 | `AUTH_REQUIRED` | Not authenticated |
| 403 | `CSRF_TOKEN_INVALID` | CSRF token invalid |
| 403 | `AUTH_PERMISSION_DENIED` | Not the post owner |
| 404 | `RESOURCE_NOT_FOUND` | Post not found |

**Example**:
```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: abc123..." \
  -X PUT http://localhost:8080/api/posts/1/unpublish
```

---

## 🧪 Usage Examples

### Complete User Flow with cURL

#### 1. Register a New User

```bash
# Register
curl -c cookies.txt \
  -X POST http://localhost:8080/api/auth/register \
  -H "Content-Type: application/json" \
  -d '{"username":"demouser","password":"securepass123"}'

# Response: 201 Created
# Session cookie automatically saved to cookies.txt
```

#### 2. Get CSRF Token

```bash
# Make any GET request to obtain CSRF token
curl -c cookies.txt -b cookies.txt \
  http://localhost:8080/api/auth/me

# Extract csrf_token from cookies.txt
# Example: csrf_token	abc123def456...
```

#### 3. Create a Draft Post

```bash
# Extract CSRF token from cookies.txt
CSRF_TOKEN=$(grep csrf_token cookies.txt | awk '{print $7}')

# Create post
curl -b cookies.txt \
  -H "X-CSRF-Token: $CSRF_TOKEN" \
  -H "Content-Type: application/json" \
  -X POST http://localhost:8080/api/posts \
  -d '{
    "title": "My First Post",
    "content": "This is the content of my first blog post.",
    "status": "draft"
  }'

# Response: 201 Created
# Note the post ID from the response (e.g., id: 1)
```

#### 4. Update Profile

```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: $CSRF_TOKEN" \
  -H "Content-Type: application/json" \
  -X PUT http://localhost:8080/api/user/profile \
  -d '{
    "display_name": "Demo User",
    "bio": "Software developer and blogger",
    "twitter_url": "https://twitter.com/demouser",
    "github_url": "https://github.com/demouser"
  }'
```

#### 5. Upload Avatar

```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: $CSRF_TOKEN" \
  -F "avatar=@/path/to/avatar.jpg" \
  http://localhost:8080/api/user/avatar

# Response includes presigned S3 URL (valid for 15 minutes)
```

#### 6. Get Profile (with Avatar URL)

```bash
curl -b cookies.txt \
  http://localhost:8080/api/user/profile

# Response includes:
# - avatar_url: Presigned S3 URL (15-minute expiration)
# - avatar_updated_at: Timestamp
# - All profile fields
```

#### 7. Publish the Draft Post

```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: $CSRF_TOKEN" \
  -X PUT http://localhost:8080/api/posts/1/publish
```

#### 8. List All Published Posts (Public)

```bash
# No authentication required
curl http://localhost:8080/api/posts?status=published
```

#### 9. List User's Own Posts (Paginated)

```bash
curl -b cookies.txt \
  "http://localhost:8080/api/posts?page=1&per_page=10"
```

#### 10. Logout

```bash
curl -b cookies.txt \
  -H "X-CSRF-Token: $CSRF_TOKEN" \
  -X POST http://localhost:8080/api/auth/logout
```

---

### Google OAuth Flow

#### 1. Initiate OAuth Flow

```bash
# Redirect user's browser to:
curl -L http://localhost:8080/api/auth/google

# This will redirect to Google's OAuth consent page
```

#### 2. Handle Callback

After user grants permission, Google redirects to:
```
http://localhost:8080/api/auth/google/callback?code=4/0AY0e-...&state=abc123...
```

The callback handler will:
1. Validate the state parameter (CSRF protection)
2. Exchange the code for access token
3. Fetch user info from Google
4. Create or update user account
5. Create session
6. Redirect to `/dashboard` with session cookie

---

### Error Handling Example

```bash
# Attempt to access protected resource without authentication
curl http://localhost:8080/api/user/profile

# Response: 401 Unauthorized
{
  "success": false,
  "error": {
    "code": "AUTH_REQUIRED",
    "message": "Not authenticated",
    "error_id": "err_x2y5z8w1"
  }
}

# Attempt to upload oversized avatar
curl -b cookies.txt \
  -H "X-CSRF-Token: $CSRF_TOKEN" \
  -F "avatar=@/path/to/large-file.jpg" \
  http://localhost:8080/api/user/avatar

# Response: 413 Payload Too Large
{
  "success": false,
  "error": {
    "code": "PAYLOAD_TOO_LARGE",
    "message": "Request body exceeds 5242880 bytes (Content-Length: 6000000)",
    "error_id": "err_p9q3r7s4"
  }
}

# Attempt to create post without CSRF token
curl -b cookies.txt \
  -H "Content-Type: application/json" \
  -X POST http://localhost:8080/api/posts \
  -d '{"title":"Test","content":"Content"}'

# Response: 403 Forbidden
{
  "success": false,
  "error": {
    "code": "CSRF_TOKEN_INVALID",
    "message": "CSRF token is invalid or missing",
    "error_id": "err_a7k3m9sd"
  }
}
```

---

## 📚 Appendix

### Data Models

#### User Model

| Field | Type | Nullable | Description |
|-------|------|----------|-------------|
| `id` | BIGINT | No | Primary key (auto-increment) |
| `username` | VARCHAR(50) | No | Unique username |
| `password` | VARCHAR(255) | Yes | PBKDF2 hashed password (NULL for OAuth users) |
| `email` | VARCHAR(255) | Yes | Email address (OAuth users) |
| `google_id` | VARCHAR(255) | Yes | Google user ID (OAuth) |
| `display_name` | VARCHAR(100) | Yes | Display name |
| `bio` | TEXT | Yes | User bio (max 500 chars) |
| `avatar_s3_key` | VARCHAR(500) | Yes | S3 object key for avatar |
| `avatar_updated_at` | TIMESTAMP | Yes | Avatar last update timestamp |
| `twitter_url` | VARCHAR(500) | Yes | Twitter profile URL |
| `github_url` | VARCHAR(500) | Yes | GitHub profile URL |
| `website_url` | VARCHAR(500) | Yes | Personal website URL |
| `created_at` | TIMESTAMP | No | Account creation timestamp |
| `updated_at` | TIMESTAMP | No | Last update timestamp |

#### Post Model

| Field | Type | Nullable | Description |
|-------|------|----------|-------------|
| `id` | BIGINT | No | Primary key (auto-increment) |
| `user_id` | BIGINT | No | Foreign key to user.id |
| `title` | VARCHAR(255) | No | Post title |
| `content` | TEXT | No | Post content |
| `status` | VARCHAR(20) | No | "draft" or "published" |
| `created_at` | TIMESTAMP | No | Post creation timestamp |
| `updated_at` | TIMESTAMP | No | Last update timestamp |

#### Session (Redis)

Sessions are stored in Redis with the following structure:

**Key Format**:
```
session:<session_id>
```

**Data Structure** (Hash):
```
user_id: "1"
created_at: "1642345678"
```

**TTL**: 604800 seconds (7 days)

---

### Environment Configuration

#### Development Environment

**Database**:
```bash
DB_HOST=localhost
DB_PORT=5432
DB_NAME=lisp_blog
DB_USER=postgres
DB_PASSWORD=password
```

**Redis**:
```bash
REDIS_HOST=localhost
REDIS_PORT=6379
REDIS_DB=0
```

**AWS S3** (development):
```bash
AWS_PROFILE=lisp-blog
AWS_REGION=ap-northeast-1
S3_AVATAR_BUCKET=lisp-blog-dev-avatar-xxxxxx
```

**Application**:
```bash
APP_ENV=development
PORT=8080
```

#### Production Environment

**Database**: Use environment variables or configuration management
**Redis**: Use environment variables
**AWS**: Use IAM roles (no credentials file)

**Application**:
```bash
APP_ENV=production
PRODUCTION_MODE=true
PORT=8080
```

**Security Headers** (production):
- Session cookies include `Secure` attribute
- CSRF cookies include `Secure` attribute
- HTTPS required

---

### Troubleshooting

#### Common Issues

**Issue**: `CSRF_TOKEN_INVALID` error on POST requests

**Solution**:
1. Ensure you're sending both the cookie and header:
   - Cookie: `csrf_token=<token>`
   - Header: `X-CSRF-Token: <token>`
2. Make a GET request first to obtain the token
3. Verify the token matches in both cookie and header

---

**Issue**: Avatar presigned URL returns 403 Forbidden

**Solution**:
1. Presigned URLs expire after 15 minutes - request a new profile to get a fresh URL
2. Verify AWS credentials are correctly configured
3. Check S3 bucket permissions

---

**Issue**: `429 Too Many Requests` error

**Solution**:
1. Check the `Retry-After` header in the response
2. Wait for the specified duration before retrying
3. Review rate limits for the specific endpoint
4. Consider implementing exponential backoff in your client

---

**Issue**: Session expires unexpectedly

**Solution**:
1. Sessions expire after 7 days of inactivity
2. Check Redis connection and configuration
3. Verify session cookie is being sent with requests
4. Ensure `SameSite=Lax` doesn't conflict with your CORS setup

---

### Changelog

| Version | Date | Changes |
|---------|------|---------|
| 1.0 | 2025-01-15 | Initial API specification document |

---

### Support

For issues, questions, or contributions:
- **GitHub Issues**: https://github.com/magnemite-coil/lisp-blog/issues
- **Documentation**: See `CLAUDE.md` for development guide
- **CHANGELOG**: See `CHANGELOG.md` for release notes

---

**End of API Specification**
