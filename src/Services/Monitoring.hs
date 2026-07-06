-- | Cloud Monitoring 模組：QueryView 形式的指標查詢（`:metrics`）。
-- 過去 1 小時、ALIGN_MEAN/60s 對齊，每條時間序列一列並附 sparkline。
-- AssistSpec 只是宣告（架構文件 §7.3）——本模組不呼叫任何 LLM。
module Services.Monitoring
  ( monitoringModule
  , parseTimeSeries
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import Data.Time (UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Network.HTTP.Types.URI (renderSimpleQuery)

import Core.Error (GcpError (..))
import Core.Fmt (downsample, fmtNum)
import Core.Http (getJSON)
import Core.Json (jArray, jNum, jObject, jText)
import Core.Types

monitoringModule :: ServiceModule
monitoringModule =
  ServiceModule
    { smId = "monitoring"
    , smTitle = "Cloud Monitoring"
    , smViews = []
    , smQueryViews = [metricsQuery]
    , smApis = ["monitoring.googleapis.com"]
    }

metricsQuery :: QueryView
metricsQuery =
  QueryView
    { qvId = "monitoring.timeseries"
    , qvTitle = "Metrics 查詢"
    , qvAliases = ["metrics", "mon", "ts"]
    , qvColumns =
        [ Column "METRIC" Expand
        , Column "LABELS" Expand
        , Column "RESOURCE" (Fixed 18)
        , Column "LAST" (Fixed 10)
        , Column "MIN" (Fixed 9)
        , Column "MAX" (Fixed 9)
        , Column "TREND (1h)" (Fixed 26)
        ]
    , qvRun = runMonitoring
    , qvAssist = Just monitoringAssistSpec
    , qvPlaceholder = "Monitoring filter（過去 1h，ALIGN_MEAN/60s）；Ctrl-A 切換自然語言模式"
    }

runMonitoring :: GcpContext -> Text -> IO (Either GcpError [Row])
runMonitoring ctx filt0
  | T.null filt =
      pure . Left . ParseError $
        "請輸入 metric filter，例如："
          <> "metric.type=\"compute.googleapis.com/instance/cpu/utilization\""
  | otherwise = do
      now <- getCurrentTime
      let start = addUTCTime (-3600) now
          params =
            [ ("filter", filt)
            , ("interval.startTime", rfc3339 start)
            , ("interval.endTime", rfc3339 now)
            , ("aggregation.alignmentPeriod", "60s")
            , ("aggregation.perSeriesAligner", "ALIGN_MEAN")
            , ("view", "FULL")
            , ("pageSize", "50")
            ]
      r <- getJSON ctx (base <> query params)
      pure (parseTimeSeries <$> r)
  where
    filt = T.strip filt0
    base = "https://monitoring.googleapis.com/v3/projects/" <> gcProject ctx <> "/timeSeries"
    query ps = decodeUtf8 (renderSimpleQuery True [(encodeUtf8 k, encodeUtf8 v) | (k, v) <- ps])

rfc3339 :: UTCTime -> Text
rfc3339 = T.pack . iso8601Show

parseTimeSeries :: Value -> [Row]
parseTimeSeries = mapMaybe tsRow . fromMaybe [] . jArray ["timeSeries"]

tsRow :: Value -> Maybe Row
tsRow v = do
  mtype <- jText ["metric", "type"] v
  let pts = fromMaybe [] (jArray ["points"] v) -- 最新在前
      vals = mapMaybe pointValue pts
  case vals of
    [] -> Nothing -- 無資料點的序列略過
    (latest : _) ->
      let chrono = reverse vals
          restype = fromMaybe "-" (jText ["resource", "type"] v)
          labels = labelText v
       in Just
            Row
              { -- labels 一併納入，同 metric 的多條序列（多台 VM…）才不會撞 key
                rowKey = mtype <> "|" <> restype <> "|" <> labels
              , rowCells =
                  [ CellText (shortMetric mtype)
                  , CellText labels
                  , CellText restype
                  , CellText (fmtNum latest)
                  , CellText (fmtNum (minimum vals))
                  , CellText (fmtNum (maximum vals))
                  , CellSpark (downsample 24 chrono)
                  ]
              , rowRaw = v
              }

-- | metric.labels + resource.labels 合併成 "k=v,k2=v2"（區分同 metric 的各條序列）。
labelText :: Value -> Text
labelText v =
  let pairs path = maybe [] (map kv . KM.toList) (jObject path v)
      kv (k, String s) = Key.toText k <> "=" <> s
      kv (k, other) = Key.toText k <> "=" <> T.pack (show other)
   in case pairs ["metric", "labels"] <> pairs ["resource", "labels"] of
        [] -> "-"
        ps -> T.intercalate "," ps

-- | 支援 doubleValue / int64Value（字串）/ distributionValue.mean。
pointValue :: Value -> Maybe Double
pointValue p =
  jNum ["value", "doubleValue"] p
    <|> jNum ["value", "int64Value"] p
    <|> jNum ["value", "distributionValue", "mean"] p

-- | 去掉 metric type 的網域前綴：
-- "compute.googleapis.com/instance/cpu/utilization" → "instance/cpu/utilization"。
shortMetric :: Text -> Text
shortMetric t = case T.dropWhile (/= '/') t of
  s | not (T.null s) -> T.drop 1 s
  _ -> t

monitoringAssistSpec :: AssistSpec
monitoringAssistSpec =
  AssistSpec
    { asDomain = "cloud-monitoring-filter"
    , asInstruction =
        T.unlines
          [ "你是 Google Cloud Monitoring 的 timeSeries filter 產生器。"
          , "把使用者的自然語言需求轉成一條合法的 Monitoring filter 運算式。"
          , "語法重點："
          , "- 必須包含 metric.type，例如："
          , "  metric.type=\"compute.googleapis.com/instance/cpu/utilization\""
          , "- 可加 resource.type、resource.label、metric.label 條件，用 AND 連接。"
          , "- 字串相等用 =，且值要加雙引號；例如 resource.label.zone=\"asia-east1-a\"。"
          , "- 不要包含時間區間或 aggregation（呼叫端已固定過去 1 小時、ALIGN_MEAN/60s）。"
          , "常用 metric.type："
          , "  compute.googleapis.com/instance/cpu/utilization"
          , "  run.googleapis.com/request_count"
          , "  run.googleapis.com/container/cpu/utilizations"
          , "  loadbalancing.googleapis.com/https/request_count"
          ]
    }
