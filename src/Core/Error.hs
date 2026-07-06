module Core.Error
  ( GcpError (..)
  , renderError
  ) where

import Data.Text (Text)
import Data.Text qualified as T

-- | 全專案統一的錯誤型別。模組函式一律回 Either GcpError，不丟例外。
data GcpError
  = AuthError Text        -- ^ 401 或取 token 失敗
  | ApiDisabled Text      -- ^ 403 且 API 未啟用
  | PermissionDenied Text -- ^ 其他 403
  | NotFound Text         -- ^ 404
  | RateLimited           -- ^ 429（Core.Http 已重試過仍失敗）
  | HttpError Int Text    -- ^ 其他 HTTP / 網路層錯誤（0 = 連線層例外）
  | ParseError Text       -- ^ JSON 解析失敗
  | ToolError Text        -- ^ 外部工具（gcloud）執行失敗
  deriving (Eq, Show)

renderError :: GcpError -> Text
renderError = \case
  AuthError m -> "認證失敗：" <> m <> "（請執行 gcloud auth login）"
  ApiDisabled m -> "API 未啟用：" <> T.take 200 m
  PermissionDenied m -> "權限不足：" <> T.take 200 m
  NotFound m -> "找不到資源：" <> T.take 200 m
  RateLimited -> "已達 API 速率限制，稍後重試"
  HttpError 0 m -> "連線錯誤：" <> T.take 200 m
  HttpError c m -> "HTTP " <> T.pack (show c) <> "：" <> T.take 200 m
  ParseError m -> "回應解析失敗：" <> T.take 200 m
  ToolError m -> T.take 300 m
