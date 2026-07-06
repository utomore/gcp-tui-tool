-- | 模組解析 golden test（架構文件 §9）。
module Main (main) where

import Control.Monad (unless)
import Data.Aeson (Value, eitherDecode)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as T
import System.Exit (exitFailure)
import System.IO (hPutStrLn, stderr)

import Data.Aeson qualified as A

import Core.Detail (DLine (..), DVal (..), buildLines, displayLines, dlineText, matchLines)
import Core.Fmt (downsample, fmtNum, sparkline)
import Core.Json (commonPrefix)
import Core.Registry (buildIndex)
import Core.Types (Cell (..), Row (..), StatusKind (..))
import Services.BigQuery (parseDatasetPages, parseJobs, parseTablePages)
import Services.CloudRun (parseServicePages)
import Services.Compute (parseInstancePages)
import Services.Logging (parseLogEntries)
import Services.Monitoring (parseTimeSeries)

main :: IO ()
main = do
  testRegistry
  testComputeParsing
  testBigQueryParsing
  testCloudRunParsing
  testLoggingParsing
  testFmt
  testMonitoringParsing
  testDetailLines
  testDetailSearch
  testCommonPrefix
  putStrLn "所有測試通過"

check :: String -> Bool -> IO ()
check label ok = unless ok $ do
  hPutStrLn stderr ("失敗：" <> label)
  exitFailure

loadFixture :: FilePath -> IO Value
loadFixture path = do
  bs <- BL.readFile path
  case eitherDecode bs of
    Left e -> do
      hPutStrLn stderr ("fixture 解析失敗（" <> path <> "）：" <> e)
      exitFailure
    Right v -> pure v

testRegistry :: IO ()
testRegistry = case buildIndex of
  Left e -> do
    hPutStrLn stderr ("Registry 驗證失敗：" <> T.unpack e)
    exitFailure
  Right _ -> pure ()

testComputeParsing :: IO ()
testComputeParsing = do
  v <- loadFixture "test/Fixtures/compute/aggregated-instances.json"
  let rows = parseInstancePages [v]
  check "compute：解析出 2 台 instance（略過 warning-only zone）" (length rows == 2)
  check "compute：名稱正確" (map (cellTextAt 0) rows == ["web-1", "db-1"])
  check "compute：rowKey 使用 selfLink" (all (T.isPrefixOf "https://" . rowKey) rows)
  check "compute：zone 取最後一段" (map (cellTextAt 1) rows == ["us-central1-a", "us-central1-a"])
  check "compute：無外部 IP 顯示 -" (cellTextAt 5 (rows !! 1) == "-")
  check "compute：每列欄位數 = 7" (all ((== 7) . length . rowCells) rows)

testBigQueryParsing :: IO ()
testBigQueryParsing = do
  jv <- loadFixture "test/Fixtures/bigquery/jobs.json"
  let jobs = parseJobs jv
  check "bq jobs：3 筆" (length jobs == 3)
  check "bq jobs：DONE→DONE" (cellStatusAt 2 (head jobs) == Just (StOk, "DONE"))
  check "bq jobs：errorResult→FAILED" (cellStatusAt 2 (jobs !! 1) == Just (StErr, "FAILED"))
  check "bq jobs：RUNNING→pending" (cellStatusAt 2 (jobs !! 2) == Just (StPending, "RUNNING"))
  check "bq jobs：creationTime 可解析" (all (isTime . (!! 4) . rowCells) jobs)
  dv <- loadFixture "test/Fixtures/bigquery/datasets.json"
  let dss = parseDatasetPages [dv]
  check "bq datasets：2 筆" (length dss == 2)
  check "bq datasets：id 與 location" (map (cellTextAt 0) dss == ["analytics", "staging"])
  tv <- loadFixture "test/Fixtures/bigquery/tables.json"
  let tbls = parseTablePages [tv]
  check "bq tables：2 筆" (length tbls == 2)
  check "bq tables：tableId" (map (cellTextAt 0) tbls == ["events", "events_view"])
  check "bq tables：TABLE→ok" (cellStatusAt 1 (head tbls) == Just (StOk, "TABLE"))
  check "bq tables：VIEW→pending" (cellStatusAt 1 (tbls !! 1) == Just (StPending, "VIEW"))
  check "bq tables：creationTime 可解析" (all (isTime . (!! 2) . rowCells) tbls)

testCloudRunParsing :: IO ()
testCloudRunParsing = do
  v <- loadFixture "test/Fixtures/cloudrun/services.json"
  let svcs = parseServicePages [v]
  check "run：2 個 service" (length svcs == 2)
  check "run：名稱取最後一段" (map (cellTextAt 0) svcs == ["api", "worker"])
  check "run：region 從資源路徑取出" (map (cellTextAt 1) svcs == ["asia-east1", "us-central1"])
  check "run：SUCCEEDED→Ready" (cellStatusAt 2 (head svcs) == Just (StOk, "Ready"))
  check "run：FAILED→Failed" (cellStatusAt 2 (svcs !! 1) == Just (StErr, "Failed"))

testLoggingParsing :: IO ()
testLoggingParsing = do
  v <- loadFixture "test/Fixtures/logging/entries.json"
  let es = parseLogEntries v
  check "logs：3 筆" (length es == 3)
  check "logs：severity ERROR" (cellStatusAt 1 (head es) == Just (StErr, "ERROR"))
  check "logs：換行摺疊為單行" (cellTextAt 3 (head es) == "Something failed at line 42")
  check "logs：jsonPayload.message 摘要" (cellTextAt 3 (es !! 1) == "request handled")
  check "logs：protoPayload.methodName 摘要" (cellTextAt 3 (es !! 2) == "google.iam.v1.SetIamPolicy")
  check "logs：缺 severity → DEFAULT" (cellStatusAt 1 (es !! 2) == Just (StPending, "DEFAULT"))

testFmt :: IO ()
testFmt = do
  check "fmt：0.30 → 0.3" (fmtNum 0.30 == "0.3")
  check "fmt：5.0 → 5" (fmtNum 5.0 == "5")
  check "fmt：0.225 → 0.225" (fmtNum 0.225 == "0.225")
  check "fmt：12345 → 12345（不變科學記號）" (fmtNum 12345 == "12345")
  check "fmt：Infinity → ∞" (fmtNum (1 / 0) == "∞")
  check "fmt：NaN → -" (fmtNum (0 / 0) == "-")
  let sp = sparkline [1, 2, 3, 4, 5, 6, 7, 8]
  check "spark：8 點 8 字元" (T.length sp == 8)
  check "spark：min→▁" (T.head sp == '▁')
  check "spark：max→█" (T.last sp == '█')
  check "spark：空 → 空字串" (sparkline [] == "")
  check "spark：全平不 crash" (T.length (sparkline [5, 5, 5]) == 3)
  check "downsample：不足不動" (downsample 10 [1, 2, 3 :: Int] == [1, 2, 3])
  check "downsample：截到上限" (length (downsample 3 [1 .. 100 :: Int]) == 3)

testMonitoringParsing :: IO ()
testMonitoringParsing = do
  v <- loadFixture "test/Fixtures/monitoring/timeseries.json"
  let ts = parseTimeSeries v
  check "mon：略過空序列 → 2 列" (length ts == 2)
  check "mon：metric 去網域前綴" (cellTextAt 0 (head ts) == "instance/cpu/utilization")
  check
    "mon：LABELS 合併 metric+resource labels"
    (cellTextAt 1 (head ts) == "instance_name=web-1,zone=asia-east1-a")
  check "mon：resource type" (cellTextAt 2 (head ts) == "gce_instance")
  check "mon：LAST 取最新點" (cellTextAt 3 (head ts) == "0.3")
  check "mon：MIN" (cellTextAt 4 (head ts) == "0.22")
  check "mon：MAX" (cellTextAt 5 (head ts) == "0.4")
  check "mon：TREND 是 sparkline" (isSpark (rowCells (head ts) !! 6))
  check "mon：int64Value 字串可解析（LAST=5）" (cellTextAt 3 (ts !! 1) == "5")
  check "mon：int64 MAX=8" (cellTextAt 5 (ts !! 1) == "8")
  check "mon：無 labels 顯示 -" (cellTextAt 1 (ts !! 1) == "-")
  check "mon：labels 納入 rowKey（不同序列不撞 key）" (rowKey (head ts) /= rowKey (ts !! 1))

testDetailLines :: IO ()
testDetailLines = do
  let obj =
        A.object
          [ "zebra" A..= ("z" :: Text)
          , "name" A..= ("web-1" :: Text)
          , "status" A..= ("RUNNING" :: Text)
          , "count" A..= (42 :: Int)
          , "ok" A..= True
          , "empty" A..= A.object []
          , "tags" A..= (["a", "b"] :: [Text])
          , "long" A..= T.replicate 200 "x"
          ]
      ls = buildLines ["status", "name"] obj
      keys = [k | DLine 0 (Just k) _ <- ls]
  check "detail：pinned 依序置頂" (take 2 keys == ["status", "name"])
  check "detail：所有頂層鍵都在" (length keys == 8)
  check
    "detail：長字串截斷至 120"
    (and [T.length t <= 120 | DLine _ _ (DText t) <- ls])
  check
    "detail：數字/布林/空物件的型別標記"
    ( DLine 0 (Just "count") (DNum "42") `elem` ls
        && DLine 0 (Just "ok") (DBool True) `elem` ls
        && DLine 0 (Just "empty") (DEmpty "{}") `elem` ls
    )
  check
    "detail：陣列元素用 - 前綴、縮排 +1"
    ( DLine 1 (Just "-") (DText "a") `elem` ls
        && DLine 0 (Just "tags") DSection `elem` ls
    )
  let multi = A.object ["msg" A..= ("line1\nline2" :: Text)]
  check
    "detail：換行摺疊成單行"
    (buildLines [] multi == [DLine 0 (Just "msg") (DText "line1␤line2")])

testDetailSearch :: IO ()
testDetailSearch = do
  let obj =
        A.object
          [ "name" A..= ("web-1" :: Text)
          , "status" A..= ("RUNNING" :: Text)
          , "zone" A..= ("asia-east1-a" :: Text)
          , "count" A..= (7 :: Int)
          ]
      pinned = ["status", "name"]
      treeLines = displayLines False pinned obj
      rawText = displayLines True pinned obj
  -- dlineText 與 displayLines(tree) 應一致
  check
    "search：dlineText 與 displayLines(tree) 一致"
    (treeLines == map dlineText (buildLines pinned obj))
  check
    "search：樹狀首行為 pinned 的 status"
    (take 1 treeLines == ["status: RUNNING"])
  -- 不分大小寫子字串比對，回傳行索引
  check "search：命中 running（不分大小寫）" (matchLines "running" treeLines == [0])
  check "search：命中 web-1 在第 2 行" (matchLines "web-1" treeLines == [1])
  check "search：無命中回空" (null (matchLines "nonexistent" treeLines))
  check "search：空字串不命中" (null (matchLines "" treeLines))
  -- raw 模式行數多於樹狀（有大括號行）
  check "search：raw 模式行數較多" (length rawText > length treeLines)
  check "search：raw 模式也能命中 name" (not (null (matchLines "\"name\"" rawText)))

testCommonPrefix :: IO ()
testCommonPrefix = do
  check "prefix：一般共同前綴" (commonPrefix ["compute", "compare", "company"] == "comp")
  check "prefix：單一元素即自身" (commonPrefix ["vm"] == "vm")
  check "prefix：無共同 → 空" (commonPrefix ["abc", "xyz"] == "")
  check "prefix：空清單 → 空" (commonPrefix [] == "")
  check "prefix：完全相同" (commonPrefix ["logs", "logs"] == "logs")

-- 小工具 -----------------------------------------------------------------------

cellTextAt :: Int -> Row -> Text
cellTextAt i r = case rowCells r !! i of
  CellText t -> t
  CellStatus _ t -> t
  CellTime _ -> "<time>"
  CellSpark _ -> "<spark>"

isSpark :: Cell -> Bool
isSpark (CellSpark _) = True
isSpark _ = False

cellStatusAt :: Int -> Row -> Maybe (StatusKind, Text)
cellStatusAt i r = case rowCells r !! i of
  CellStatus k t -> Just (k, t)
  _ -> Nothing

isTime :: Cell -> Bool
isTime (CellTime _) = True
isTime _ = False
