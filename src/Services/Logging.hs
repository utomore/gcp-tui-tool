-- | Cloud Logging 模組：QueryView 形式的日誌搜尋（`:logs`）。
-- AssistSpec 只是宣告（架構文件 §7.3）——本模組不呼叫任何 LLM。
module Services.Logging
  ( loggingModule
  , parseLogEntries
  ) where

import Data.Aeson (Value, object, (.=))
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

import Core.Error (GcpError)
import Core.Http (postJSON)
import Core.Json (jArray, jText, parseTime)
import Core.Types

loggingModule :: ServiceModule
loggingModule =
  ServiceModule
    { smId = "logging"
    , smTitle = "Cloud Logging"
    , smViews = []
    , smQueryViews = [logsQuery]
    , smApis = ["logging.googleapis.com"]
    }

logsQuery :: QueryView
logsQuery =
  QueryView
    { qvId = "logging.search"
    , qvTitle = "Logs 搜尋"
    , qvAliases = ["logs", "log"]
    , qvColumns =
        [ Column "TIME" (Fixed 6)
        , Column "SEVERITY" (Fixed 9)
        , Column "RESOURCE" (Fixed 22)
        , Column "MESSAGE" Expand
        ]
    , qvRun = searchLogs
    , qvAssist = Just loggingAssistSpec
    , qvPlaceholder = "Logging filter（空白 = 最新日誌）；Ctrl-A 切換自然語言模式"
    }

searchLogs :: GcpContext -> Text -> IO (Either GcpError [Row])
searchLogs ctx flt = do
  let body =
        object $
          [ "resourceNames" .= ["projects/" <> gcProject ctx]
          , "orderBy" .= ("timestamp desc" :: Text)
          , "pageSize" .= (100 :: Int)
          ]
            <> ["filter" .= flt | not (T.null flt)]
  r <- postJSON ctx "https://logging.googleapis.com/v2/entries:list" body
  pure (parseLogEntries <$> r)

parseLogEntries :: Value -> [Row]
parseLogEntries = maybe [] (mapMaybe entryRow) . jArray ["entries"]
  where
    entryRow v = do
      let ts = jText ["timestamp"] v
          time = maybe (CellText "-") CellTime (ts >>= parseTime)
          sev = fromMaybe "DEFAULT" (jText ["severity"] v)
          res = fromMaybe "-" (jText ["resource", "type"] v)
          msg = summaryOf v
      key <- jText ["insertId"] v `orElse` ts
      pure
        Row
          { rowKey = key
          , rowCells = [time, CellStatus (sevKind sev) sev, CellText res, CellText msg]
          , rowRaw = v
          }
    orElse a b = case a of
      Just x -> Just x
      Nothing -> b

summaryOf :: Value -> Text
summaryOf v =
  clean . fromMaybe "(無文字內容)" $
    jText ["textPayload"] v
      `orMaybe` jText ["jsonPayload", "message"] v
      `orMaybe` jText ["jsonPayload", "msg"] v
      `orMaybe` jText ["protoPayload", "methodName"] v
  where
    orMaybe (Just x) _ = Just x
    orMaybe Nothing y = y
    clean = T.take 300 . T.unwords . T.words -- 摺疊換行與連續空白

sevKind :: Text -> StatusKind
sevKind = \case
  "EMERGENCY" -> StErr
  "ALERT" -> StErr
  "CRITICAL" -> StErr
  "ERROR" -> StErr
  "WARNING" -> StWarn
  "NOTICE" -> StOk
  "INFO" -> StOk
  _ -> StPending -- DEBUG / DEFAULT：低調顯示

loggingAssistSpec :: AssistSpec
loggingAssistSpec =
  AssistSpec
    { asDomain = "cloud-logging-filter"
    , asInstruction =
        T.unlines
          [ "你是 Google Cloud Logging 查詢 filter 的產生器。"
          , "把使用者的自然語言需求轉成一條合法的 Logging filter 運算式。"
          , "語法重點："
          , "- 比較：resource.type=\"gce_instance\"、severity>=ERROR、httpRequest.status>=500"
          , "- 邏輯：AND、OR、NOT；字串包含用 :（如 textPayload:\"timeout\"）"
          , "- 時間：timestamp>=\"2026-01-01T00:00:00Z\"，相對時間不支援，"
          , "  「過去一小時」這類需求請省略 timestamp 條件（呼叫端已依時間排序取最新）。"
          , "- 常用 resource.type：gce_instance、cloud_run_revision、bigquery_resource、"
          , "  k8s_container、audited_resource"
          ]
    }
