-- | 認證：向 gcloud 借 access token，記憶體快取 50 分鐘（架構文件 §8.1）。
module Core.Auth
  ( newTokenSource
  , defaultProject
  , listProjects
  ) where

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime, getCurrentTime)

import Core.Error (GcpError (..), renderError)
import Core.Gcloud (runGcloud)

-- | 建立帶快取的 token 來源；回傳的 IO 動作可安全重複呼叫。
newTokenSource :: IO (IO (Either GcpError Text))
newTokenSource = do
  ref <- newIORef (Nothing :: Maybe (Text, UTCTime))
  pure $ do
    now <- getCurrentTime
    cached <- readIORef ref
    case cached of
      Just (tok, expiry) | expiry > now -> pure (Right tok)
      _ -> do
        r <- runGcloud ["auth", "print-access-token"]
        case r of
          Right tok -> do
            writeIORef ref (Just (tok, addUTCTime 3000 now)) -- 50 分鐘
            pure (Right tok)
          Left e -> pure (Left (AuthError (renderError e)))

-- | 列出可存取的 GCP 專案 ID（供命令選單的專案切換器）。
-- 依架構文件 §2 屬 gcloud 少數特例（與 defaultProject 同性質）。
listProjects :: IO (Either GcpError [Text])
listProjects = do
  r <- runGcloud ["projects", "list", "--format=value(projectId)", "--sort-by=projectId"]
  pure (fmap (filter (not . T.null) . map T.strip . T.lines) r)

-- | gcloud 目前設定的預設專案。
defaultProject :: IO (Either GcpError Text)
defaultProject = do
  r <- runGcloud ["config", "get-value", "project"]
  pure $ case r of
    Right p
      | p == "" || p == "(unset)" ->
          Left (ToolError "gcloud 未設定預設專案；請用 --project 指定或 gcloud config set project <id>")
      | otherwise -> Right p
    Left e -> Left e
