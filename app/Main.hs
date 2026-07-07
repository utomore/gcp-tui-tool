module Main (main) where

import Control.Monad (when)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (diffUTCTime, getCurrentTime)
import Network.HTTP.Client.TLS (newTlsManager)
import System.Environment (getArgs)
import System.Exit (die, exitSuccess)

import Core.Assist (assistFromEnv)
import Core.Auth (defaultProject, newTokenSource)
import Core.Error (renderError)
import Core.Registry (Index (..), buildIndex)
import Core.Types (Drill (..), GcpContext (..), ResourceView (..))
import UI.App (runApp)

main :: IO ()
main = do
  args <- getArgs
  when ("--help" `elem` args || "-h" `elem` args) $ do
    putStrLn usage
    exitSuccess
  when ("--version" `elem` args) $ do
    putStrLn "gcp-tool 0.1.0.0"
    exitSuccess
  let readOnly = "--read-only" `elem` args
      mproj = valueAfter "--project" args
  tokenSrc <- newTokenSource
  -- fail-fast：未登入 gcloud 就直接離開（架構文件 §8.1）
  t0 <- tokenSrc
  case t0 of
    Left e -> die (T.unpack (renderError e))
    Right _ -> pure ()
  proj <- case mproj of
    Just p -> pure (T.pack p)
    Nothing -> defaultProject >>= either (die . T.unpack . renderError) pure
  mgr <- newTlsManager
  assist <- assistFromEnv mgr
  let ctx =
        GcpContext
          { gcProject = proj
          , gcToken = tokenSrc
          , gcManager = mgr
          , gcReadOnly = readOnly
          , gcAssist = assist
          }
  if "--probe" `elem` args
    then probe ctx
    else runApp ctx

-- | 診斷模式：不進 TUI，對每個註冊的 view 跑一次 fetch 並計時；
-- 若該 view 可鑽入（rvDrill），再以第一列鑽入子 view 跑一次，驗證鑽入資料路徑。
probe :: GcpContext -> IO ()
probe ctx = case buildIndex of
  Left e -> die (T.unpack e)
  Right ix -> mapM_ (probeOne "") (Map.toList (ixViews ix))
  where
    probeOne indent (vid, rv) = do
      t0 <- getCurrentTime
      r <- rvFetch rv ctx
      t1 <- getCurrentTime
      putStrLn $
        indent
          <> T.unpack vid
          <> "  "
          <> show (diffUTCTime t1 t0)
          <> "  "
          <> either (T.unpack . renderError) (\rows -> show (length rows) <> " rows") r
      -- 有子資源 → 用第一列鑽入並再 fetch 一次
      case (rvDrill rv, r) of
        (Just d, Right (row : _)) -> do
          let child = drillInto d row
          probeOne (indent <> "  └ ") (rvId child, child)
        _ -> pure ()

valueAfter :: String -> [String] -> Maybe String
valueAfter flag (a : b : rest)
  | a == flag = Just b
  | otherwise = valueAfter flag (b : rest)
valueAfter _ _ = Nothing

usage :: String
usage =
  unlines
    [ "gcp-tool — k9s 風格的 GCP TUI"
    , ""
    , "用法：gcp-tool [--project <id>] [--read-only]"
    , ""
    , "  --project <id>   指定 GCP 專案（預設取 gcloud config）"
    , "  --read-only      唯讀模式，隱藏所有操作"
    , ""
    , "環境變數："
    , "  GEMINI_API_KEY         啟用 AI Assist（自然語言產生查詢）"
    , "  GCP_TOOL_ASSIST_MODEL  覆寫模型（預設 gemini-2.5-flash）"
    ]
