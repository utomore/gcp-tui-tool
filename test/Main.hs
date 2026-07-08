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
import Core.Fmt (downsample, fmtBytes, fmtNum, sparkline)
import Core.Json (commonPrefix)
import Core.Registry (buildIndex)
import Core.Types (Cell (..), Row (..), StatusKind (..))
import UI.State (PaletteItem (..), PaletteKind (..), filterRows, fuzzyScore, paletteSigil, rankItems)
import Services.ArtifactRegistry (parsePackages, parseRepositories)
import Services.BigQuery (parseDatasetPages, parseJobs, parseTablePages)
import Services.CloudBuild (fmtDuration, parseBuilds, parseTriggers)
import Services.CloudFunctions (parseFunctions)
import Services.CloudRun (parseServicePages)
import Services.CloudSQL (parseDatabases, parseInstances)
import Services.Compute (parseInstancePages)
import Services.LoadBalancing (parseBackendServices, parseForwardingRules, parseHttpProxies, parseHttpsProxies)
import Services.Logging (parseLogEntries)
import Services.Monitoring (parseTimeSeries)
import Services.Network (parseFirewalls, parseNats, parseNetworks, parseRouters, parseSubnets)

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
  testPalette
  testFmtBytesDuration
  testNewModules
  testNestedFilter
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

testPalette :: IO ()
testPalette = do
  -- 引導符號解析
  check "palette：: → 模組模式" (paletteSigil ":vm" == (':', "vm"))
  check "palette：> → 指令模式" (paletteSigil ">refresh" == ('>', "refresh"))
  check "palette：@ → 動作模式" (paletteSigil "@C" == ('@', "C"))
  check "palette：% → 專案模式" (paletteSigil "%prod" == ('%', "prod"))
  check "palette：無符號預設模組" (paletteSigil "vm" == (':', "vm"))
  check "palette：符號後空白略過" (paletteSigil ": vms" == (':', "vms"))
  -- 模糊比對
  check "fuzzy：前綴命中分數 0" (fuzzyScore "vm" "vm instances" == Just 0)
  check "fuzzy：子序列命中" (fuzzyScore "cr" "cloud run" /= Nothing)
  check "fuzzy：非子序列不命中" (fuzzyScore "zzz" "cloud run" == Nothing)
  check "fuzzy：不分大小寫" (fuzzyScore "RUN" "cloud run" /= Nothing)
  check "fuzzy：空 needle 命中" (fuzzyScore "" "anything" == Just 0)
  check
    "fuzzy：越貼近分數越低"
    (fuzzyScore "run" "run" < fuzzyScore "run" "cloud run")
  -- 排序過濾
  let items =
        [ PaletteItem PKView "compute.instances" "compute.instances" "Compute 執行個體 (vm vms)"
        , PaletteItem PKView "bigquery.datasets" "bigquery.datasets" "BigQuery 資料集 (ds)"
        , PaletteItem PKQuery "logging.logs" "logging.logs" "Cloud Logging (logs)"
        ]
  check "rank：空過濾保留全部原序" (map piId (rankItems "" items) == map piId items)
  check
    "rank：vm 只命中 compute（別名比對）"
    (map piId (rankItems "vm" items) == ["compute.instances"])
  check
    "rank：logs 只命中 logging"
    (map piId (rankItems "logs" items) == ["logging.logs"])

testFmtBytesDuration :: IO ()
testFmtBytesDuration = do
  check "bytes：< 1KB" (fmtBytes 512 == "512 B")
  check "bytes：1.5KB" (fmtBytes 1536 == "1.5 KB")
  check "bytes：1GB" (fmtBytes 1073741824 == "1 GB")
  check "bytes：負數 → -" (fmtBytes (-1) == "-")
  check "duration：Nothing → -" (fmtDuration Nothing == "-")
  check "duration：秒" (fmtDuration (Just 5) == "5s")
  check "duration：分秒" (fmtDuration (Just 83) == "1m23s")
  check "duration：時分" (fmtDuration (Just 3720) == "1h2m")

testNewModules :: IO ()
testNewModules = do
  -- Artifact Registry
  ar <- loadFixture "test/Fixtures/artifactregistry/repositories.json"
  let repos = parseRepositories [ar]
  check "AR：解析出 repo" (not (null repos))
  check "AR：名稱取最後一段" (cellTextAt 0 (head repos) == "billing")
  check "AR：format" (cellTextAt 1 (head repos) == "DOCKER")
  check "AR：size 人類可讀" (cellTextAt 4 (head repos) == "173.3 MB")
  -- Artifact Registry packages（鑽入）
  pkgv <- loadFixture "test/Fixtures/artifactregistry/packages.json"
  let pkgs = parsePackages [pkgv]
  check "AR packages：解析出 package" (not (null pkgs))
  check "AR packages：名稱取最後一段" (cellTextAt 0 (head pkgs) == "phpmyadmin")
  -- Cloud Functions
  fns <- loadFixture "test/Fixtures/cloudfunctions/functions.json"
  let fs = parseFunctions [fns]
  check "fn：解析出 function" (not (null fs))
  check "fn：GEN_2 → 2" (cellTextAt 1 (head fs) == "2")
  check "fn：runtime" (cellTextAt 2 (head fs) == "python310")
  check "fn：ACTIVE → StOk" (cellStatusAt 4 (head fs) == Just (StOk, "ACTIVE"))
  -- Cloud SQL
  sqlv <- loadFixture "test/Fixtures/cloudsql/instances.json"
  let insts = parseInstances [sqlv]
  check "sql：解析出 instance" (not (null insts))
  check "sql：RUNNABLE → StOk" (cellStatusAt 4 (head insts) == Just (StOk, "RUNNABLE"))
  check "sql：取 PRIMARY IP" (cellTextAt 5 (head insts) /= "-")
  dbv <- loadFixture "test/Fixtures/cloudsql/databases.json"
  let dbs = parseDatabases [dbv]
  check "sql databases：2 筆" (length dbs == 2)
  check "sql databases：charset" (cellTextAt 1 (head dbs) == "utf8")
  -- Networks
  nv <- loadFixture "test/Fixtures/network/networks.json"
  let nets = parseNetworks [nv]
  check "net：解析出 network" (not (null nets))
  check "net：autoCreate=false → CUSTOM" (cellTextAt 1 (head nets) == "CUSTOM")
  check "net：routing mode" (cellTextAt 2 (head nets) == "GLOBAL")
  -- Subnets (aggregated)
  sv <- loadFixture "test/Fixtures/network/subnetworks-aggregated.json"
  let subs = parseSubnets [sv]
  check "subnet：跨區攤平 ≥ 2" (length subs >= 2)
  check "subnet：region 取最後一段" (cellTextAt 1 (head subs) /= "-")
  check "subnet：CIDR 非空" (all (\r -> cellTextAt 3 r /= "") subs)
  -- Firewalls
  fw <- loadFixture "test/Fixtures/network/firewalls.json"
  let fws = parseFirewalls [fw]
  check "fw：解析出 rule" (not (null fws))
  check "fw：INGRESS 方向" (cellTextAt 2 (head fws) == "INGRESS")
  check "fw：ALLOW 動作著色" (cellStatusAt 4 (head fws) == Just (StOk, "ALLOW"))
  -- Routers + NAT (same aggregated fixture)
  rv <- loadFixture "test/Fixtures/network/routers-aggregated.json"
  let routers = parseRouters [rv]
      nats = parseNats [rv]
  check "router：解析出 router" (not (null routers))
  check "nat：從 routers 攤平出 NAT" (not (null nats))
  check "nat：rowKey 為 router/nat" (all (T.isInfixOf "/" . rowKey) nats)
  -- Load Balancing
  frv <- loadFixture "test/Fixtures/lb/forwardingRules-aggregated.json"
  let frs = parseForwardingRules [frv]
  check "lb：解析出 forwarding rule" (not (null frs))
  check "lb：global scope 由 aggregated 鍵推導" (cellTextAt 1 (head frs) == "global")
  bsv <- loadFixture "test/Fixtures/lb/backendServices-aggregated.json"
  let bss = parseBackendServices [bsv]
  check "lb backend：解析出 backend service" (not (null bss))
  -- Target proxies（HTTPS / HTTP）
  hpv <- loadFixture "test/Fixtures/lb/targetHttpsProxies-aggregated.json"
  let httpsProxies = parseHttpsProxies [hpv]
  check "lb proxy：解析出 HTTPS proxy" (not (null httpsProxies))
  check "lb proxy：HTTPS 標綠" (cellStatusAt 2 (head httpsProxies) == Just (StOk, "HTTPS"))
  hpv2 <- loadFixture "test/Fixtures/lb/targetHttpProxies-aggregated.json"
  let httpProxies = parseHttpProxies [hpv2]
  check "lb proxy：HTTP 標黃" (cellStatusAt 2 (head httpProxies) == Just (StWarn, "HTTP"))
  -- Cloud Build
  bv <- loadFixture "test/Fixtures/cloudbuild/builds.json"
  let builds = parseBuilds [bv]
  check "build：解析出 build" (not (null builds))
  check "build：SUCCESS → StOk" (cellStatusAt 1 (head builds) == Just (StOk, "SUCCESS"))
  tv2 <- loadFixture "test/Fixtures/cloudbuild/triggers.json"
  let trigs = parseTriggers [tv2]
  check "trigger：解析出 trigger" (not (null trigs))

testNestedFilter :: IO ()
testNestedFilter = do
  let mk name status = Row name [CellText name, CellStatus StOk status] A.Null
      rows = [mk "web-1" "RUNNING", mk "web-2" "STOPPED", mk "db-1" "RUNNING"]
  check "filter：單一 token" (map rowKey (filterRows "web" rows) == ["web-1", "web-2"])
  check "filter：兩個 token 疊加 AND（nested）" (map rowKey (filterRows "web running" rows) == ["web-1"])
  check "filter：token 可跨欄位命中" (map rowKey (filterRows "running 1" rows) == ["web-1", "db-1"])
  check "filter：空白 → 全部" (length (filterRows "   " rows) == 3)
  check "filter：不分大小寫" (map rowKey (filterRows "WEB" rows) == ["web-1", "web-2"])
  check "filter：多餘空白不影響" (map rowKey (filterRows "  web   running  " rows) == ["web-1"])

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
