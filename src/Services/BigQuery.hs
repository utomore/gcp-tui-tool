-- | BigQuery 模組：datasets 與 jobs（含 cancel 操作）。
module Services.BigQuery
  ( bigqueryModule
  , parseDatasetPages
  , parseJobs
  , parseTablePages
  ) where

import Data.Aeson (Value, object)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Text.Read (readMaybe)

import Core.Error (GcpError (..))
import Core.Http (getJSON, getPaginated, postJSON)
import Core.Json (jArray, jText)
import Core.Types

bigqueryModule :: ServiceModule
bigqueryModule =
  ServiceModule
    { smId = "bigquery"
    , smTitle = "BigQuery"
    , smViews = [datasetsView, jobsView]
    , smQueryViews = []
    , smApis = ["bigquery.googleapis.com"]
    }

-- Datasets --------------------------------------------------------------------

datasetsView :: ResourceView
datasetsView =
  ResourceView
    { rvId = "bigquery.datasets"
    , rvTitle = "BigQuery Datasets"
    , rvAliases = ["datasets", "bq.datasets", "ds"]
    , rvColumns =
        [ Column "DATASET" Expand
        , Column "LOCATION" (Fixed 16)
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            ( "https://bigquery.googleapis.com/bigquery/v2/projects/"
                <> gcProject ctx
                <> "/datasets?maxResults=200"
            )
        pure (parseDatasetPages <$> pages)
    , rvDescribe = \ctx r ->
        -- datasets.get 才有 access 清單、預設過期時間等完整資訊
        case jText ["datasetReference", "datasetId"] (rowRaw r) of
          Just ds ->
            getJSON
              ctx
              ( "https://bigquery.googleapis.com/bigquery/v2/projects/"
                  <> gcProject ctx
                  <> "/datasets/"
                  <> ds
              )
          Nothing -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing -- datasets 很少變動，手動刷新即可
    , rvDetailSchema = Just (DetailSchema ["datasetReference", "location", "access"])
    , rvDrill = Just (Drill "tables" tablesForDataset) -- Enter → 該 dataset 的 tables
    }

parseDatasetPages :: [Value] -> [Row]
parseDatasetPages = concatMap (maybe [] (mapMaybe dsRow) . jArray ["datasets"])
  where
    dsRow v = do
      dsId <- jText ["datasetReference", "datasetId"] v
      let loc = fromMaybe "-" (jText ["location"] v)
      pure
        Row
          { rowKey = fromMaybe dsId (jText ["id"] v)
          , rowCells = [CellText dsId, CellText loc]
          , rowRaw = v
          }

-- Tables（由 dataset 鑽入）-----------------------------------------------------

-- | 依父 dataset 列建構其 tables 子 view（rvId 含 dataset scope 以區分快取）。
tablesForDataset :: Row -> ResourceView
tablesForDataset dsRow =
  ResourceView
    { rvId = "bigquery.tables@" <> dsId
    , rvTitle = "BigQuery Tables · " <> dsId
    , rvAliases = [] -- 動態 view，不進 palette
    , rvColumns =
        [ Column "TABLE" Expand
        , Column "TYPE" (Fixed 18)
        , Column "CREATED" (Fixed 7)
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            ( "https://bigquery.googleapis.com/bigquery/v2/projects/"
                <> gcProject ctx
                <> "/datasets/"
                <> dsId
                <> "/tables?maxResults=300"
            )
        pure (parseTablePages <$> pages)
    , rvDescribe = \ctx r ->
        -- tables.get 才有 schema、numRows、numBytes
        case jText ["tableReference", "tableId"] (rowRaw r) of
          Just tid ->
            getJSON
              ctx
              ( "https://bigquery.googleapis.com/bigquery/v2/projects/"
                  <> gcProject ctx
                  <> "/datasets/"
                  <> dsId
                  <> "/tables/"
                  <> tid
              )
          Nothing -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema =
        Just (DetailSchema ["tableReference", "type", "numRows", "numBytes", "schema", "creationTime"])
    , rvDrill = Nothing
    }
  where
    dsId = fromMaybe "?" (jText ["datasetReference", "datasetId"] (rowRaw dsRow))

parseTablePages :: [Value] -> [Row]
parseTablePages = concatMap (maybe [] (mapMaybe tblRow) . jArray ["tables"])
  where
    tblRow v = do
      tid <- jText ["tableReference", "tableId"] v
      let typ = fromMaybe "TABLE" (jText ["type"] v)
          created = maybe (CellText "-") CellTime (jText ["creationTime"] v >>= epochMs)
      pure
        Row
          { rowKey = fromMaybe tid (jText ["id"] v)
          , rowCells = [CellText tid, CellStatus (tableKind typ) typ, created]
          , rowRaw = v
          }
    tableKind = \case
      "TABLE" -> StOk
      "VIEW" -> StPending
      "MATERIALIZED_VIEW" -> StPending
      "EXTERNAL" -> StWarn
      "SNAPSHOT" -> StWarn
      _ -> StWarn

-- Jobs ------------------------------------------------------------------------

jobsView :: ResourceView
jobsView =
  ResourceView
    { rvId = "bigquery.jobs"
    , rvTitle = "BigQuery Jobs"
    , rvAliases = ["bq", "jobs", "bq.jobs"]
    , rvColumns =
        [ Column "JOB ID" Expand
        , Column "TYPE" (Fixed 8)
        , Column "STATE" (Fixed 10)
        , Column "USER" (Fixed 26)
        , Column "AGE" (Fixed 6)
        ]
    , rvFetch = \ctx -> do
        -- 只抓最近 100 筆（自己的 job）；job 歷史可能極大，刻意不追分頁
        r <-
          getJSON
            ctx
            ( "https://bigquery.googleapis.com/bigquery/v2/projects/"
                <> gcProject ctx
                <> "/jobs?maxResults=100&projection=full"
            )
        pure (parseJobs <$> r)
    , rvDescribe = \ctx r ->
        -- jobs.get 才有完整 statistics（bytes processed、query plan…）
        case jText ["jobReference", "jobId"] (rowRaw r) of
          Just jid ->
            getJSON
              ctx
              ( "https://bigquery.googleapis.com/bigquery/v2/projects/"
                  <> gcProject ctx
                  <> "/jobs/"
                  <> jid
                  <> maybe "" ("?location=" <>) (jText ["jobReference", "location"] (rowRaw r))
              )
          Nothing -> pure (Right (rowRaw r))
    , rvActions = [Action 'C' "cancel" True cancelJob]
    , rvPollSec = Just 30
    , rvDetailSchema =
        Just (DetailSchema ["jobReference", "status", "statistics", "configuration", "user_email"])
    , rvDrill = Nothing
    }

parseJobs :: Value -> [Row]
parseJobs = maybe [] (mapMaybe jobRow) . jArray ["jobs"]
  where
    jobRow v = do
      jid <- jText ["jobReference", "jobId"] v
      let jtype = fromMaybe "-" (jText ["configuration", "jobType"] v)
          rawState = fromMaybe "UNKNOWN" (jText ["status", "state"] v)
          failed = jText ["status", "errorResult", "reason"] v
          (kind, stateTxt) = case (rawState, failed) of
            ("DONE", Just _) -> (StErr, "FAILED")
            ("DONE", Nothing) -> (StOk, "DONE")
            ("RUNNING", _) -> (StPending, "RUNNING")
            ("PENDING", _) -> (StPending, "PENDING")
            _ -> (StWarn, rawState)
          user = fromMaybe "-" (jText ["user_email"] v)
          age =
            maybe (CellText "-") CellTime $
              jText ["statistics", "creationTime"] v >>= epochMs
      pure
        Row
          { rowKey = fromMaybe jid (jText ["id"] v)
          , rowCells = [CellText jid, CellText jtype, CellStatus kind stateTxt, CellText user, age]
          , rowRaw = v
          }

-- | BigQuery 的時間戳是「毫秒 epoch 字串」。
epochMs :: Text -> Maybe UTCTime
epochMs t = do
  ms <- readMaybe (T.unpack t) :: Maybe Integer
  pure (posixSecondsToUTCTime (fromIntegral ms / 1000))

cancelJob :: GcpContext -> Row -> IO (Either GcpError Text)
cancelJob ctx row = do
  let v = rowRaw row
  case jText ["jobReference", "jobId"] v of
    Nothing -> pure (Left (ParseError "job 缺少 jobReference.jobId"))
    Just jid -> do
      let loc = maybe "" ("?location=" <>) (jText ["jobReference", "location"] v)
      r <-
        postJSON
          ctx
          ( "https://bigquery.googleapis.com/bigquery/v2/projects/"
              <> gcProject ctx
              <> "/jobs/"
              <> jid
              <> "/cancel"
              <> loc
          )
          (object [])
      pure (fmap (const ("cancel 已送出：" <> jid)) r)
