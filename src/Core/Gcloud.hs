-- | gcloud 子行程封裝。依架構文件 §2：只用於認證與少數特例，
-- 資料抓取一律走 Core.Http（REST）。
module Core.Gcloud
  ( runGcloud
  ) where

import Control.Exception (IOException, try)
import Data.Text (Text)
import Data.Text qualified as T
import System.Exit (ExitCode (..))
import System.Process (readProcessWithExitCode)

import Core.Error (GcpError (..))

runGcloud :: [String] -> IO (Either GcpError Text)
runGcloud args = do
  r <- try (readProcessWithExitCode "gcloud" args "")
  pure $ case r of
    Left (e :: IOException) ->
      Left (ToolError ("無法執行 gcloud（未安裝或不在 PATH）：" <> T.pack (show e)))
    Right (ExitSuccess, out, _) -> Right (T.strip (T.pack out))
    Right (ExitFailure c, _, err) ->
      Left (ToolError ("gcloud 失敗（exit " <> T.pack (show c) <> "）：" <> T.strip (T.pack err)))
