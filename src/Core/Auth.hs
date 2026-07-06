-- | 認證：向 gcloud 借 access token，記憶體快取 50 分鐘（架構文件 §8.1）。
module Core.Auth
  ( newTokenSource
  , defaultProject
  ) where

import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Text (Text)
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
