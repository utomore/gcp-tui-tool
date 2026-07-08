-- | Cloud Build 模組（v1）：builds 與 triggers。
module Services.CloudBuild
  ( cloudBuildModule
  , parseBuilds
  , parseTriggers
  , fmtDuration
  ) where

import Data.Aeson (Value)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (diffUTCTime)

import Core.Http (getJSON, getPaginated)
import Core.Json (jArray, jBool, jText, parseTime, tshow)
import Core.Types

cloudBuildModule :: ServiceModule
cloudBuildModule =
  ServiceModule
    { smId = "cloudbuild"
    , smTitle = "Cloud Build"
    , smViews = [buildsView, triggersView]
    , smQueryViews = []
    , smApis = ["cloudbuild.googleapis.com"]
    }

-- Builds ----------------------------------------------------------------------

buildsView :: ResourceView
buildsView =
  ResourceView
    { rvId = "cloudbuild.builds"
    , rvTitle = "Cloud Build Builds"
    , rvAliases = ["builds", "cloudbuild", "cb"]
    , rvColumns =
        [ Column "BUILD ID" Expand
        , Column "STATUS" (Fixed 11)
        , Column "TRIGGER" (Fixed 22)
        , Column "DURATION" (Fixed 10)
        , Column "CREATED" (Fixed 8)
        ]
    , rvFetch = \ctx -> do
        -- 只抓最近 100 筆；build 歷史可能極大，刻意不追分頁（同 BigQuery jobs）
        r <-
          getJSON
            ctx
            ( "https://cloudbuild.googleapis.com/v1/projects/"
                <> gcProject ctx
                <> "/builds?pageSize=100"
            )
        pure (parseBuilds . (: []) <$> r)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Just 30
    , rvDetailSchema =
        Just (DetailSchema ["id", "status", "source", "steps", "images", "timing", "logUrl"])
    , rvDrill = Nothing
    }

parseBuilds :: [Value] -> [Row]
parseBuilds = concatMap (maybe [] (mapMaybe buildRow) . jArray ["builds"])
  where
    buildRow v = do
      bid <- jText ["id"] v
      let status = fromMaybe "STATUS_UNKNOWN" (jText ["status"] v)
          trigger =
            fromMaybe "-" $
              orElse
                (jText ["substitutions", "TRIGGER_NAME"] v)
                (shortId <$> jText ["buildTriggerId"] v)
          dur = fmtDuration (durationOf v)
          created = maybe (CellText "-") CellTime (jText ["createTime"] v >>= parseTime)
      pure
        Row
          { rowKey = bid
          , rowCells =
              [ CellText (shortId bid)
              , CellStatus (statusKind status) status
              , CellText trigger
              , CellText dur
              , created
              ]
          , rowRaw = v
          }
    shortId = T.take 8
    durationOf v = do
      s <- jText ["startTime"] v >>= parseTime
      f <- jText ["finishTime"] v >>= parseTime
      pure (realToFrac (diffUTCTime f s) :: Double)

-- | 秒數轉精簡時長（"83" → "1m23s"、"5" → "5s"）。
fmtDuration :: Maybe Double -> Text
fmtDuration Nothing = "-"
fmtDuration (Just secs)
  | secs < 0 = "-"
  | s < 60 = tshow s <> "s"
  | s < 3600 = tshow (s `div` 60) <> "m" <> tshow (s `mod` 60) <> "s"
  | otherwise = tshow (s `div` 3600) <> "h" <> tshow ((s `mod` 3600) `div` 60) <> "m"
  where
    s = round secs :: Integer

statusKind :: Text -> StatusKind
statusKind = \case
  "SUCCESS" -> StOk
  "WORKING" -> StPending
  "QUEUED" -> StPending
  "PENDING" -> StPending
  "FAILURE" -> StErr
  "INTERNAL_ERROR" -> StErr
  "TIMEOUT" -> StErr
  "CANCELLED" -> StWarn
  "EXPIRED" -> StWarn
  _ -> StWarn

-- Triggers --------------------------------------------------------------------

triggersView :: ResourceView
triggersView =
  ResourceView
    { rvId = "cloudbuild.triggers"
    , rvTitle = "Cloud Build Triggers"
    , rvAliases = ["triggers", "buildtriggers", "bt"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "STATE" (Fixed 10)
        , Column "EVENT" (Fixed 18)
        , Column "FILENAME" (Fixed 20)
        , Column "CREATED" (Fixed 8)
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            ( "https://cloudbuild.googleapis.com/v1/projects/"
                <> gcProject ctx
                <> "/triggers?pageSize=100"
            )
        pure (parseTriggers <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema =
        Just (DetailSchema ["name", "disabled", "github", "triggerTemplate", "filename", "createTime"])
    , rvDrill = Nothing
    }

parseTriggers :: [Value] -> [Row]
parseTriggers = concatMap (maybe [] (mapMaybe trigRow) . jArray ["triggers"])
  where
    trigRow v = do
      name <- orElse (jText ["name"] v) (jText ["id"] v)
      let disabled = jBool ["disabled"] v == Just True
          state = if disabled then CellStatus StWarn "DISABLED" else CellStatus StOk "ENABLED"
          event = eventOf v
          filename = fromMaybe "-" (jText ["filename"] v)
          created = maybe (CellText "-") CellTime (jText ["createTime"] v >>= parseTime)
      pure
        Row
          { rowKey = fromMaybe name (jText ["id"] v)
          , rowCells =
              [ CellText name
              , state
              , CellText event
              , CellText filename
              , created
              ]
          , rowRaw = v
          }
    eventOf v
      | Just repo <- jText ["github", "name"] v = "github:" <> repo
      | Just _ <- jText ["triggerTemplate", "repoName"] v =
          "repo:" <> fromMaybe "-" (jText ["triggerTemplate", "repoName"] v)
      | Just _ <- jText ["pubsubConfig", "topic"] v = "pubsub"
      | Just _ <- jText ["webhookConfig", "secret"] v = "webhook"
      | otherwise = "-"

orElse :: Maybe a -> Maybe a -> Maybe a
orElse (Just x) _ = Just x
orElse Nothing y = y
