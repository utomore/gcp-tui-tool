-- | Cloud Run 模組（Admin API v2）。
module Services.CloudRun
  ( cloudRunModule
  , parseServicePages
  ) where

import Data.Aeson (Value)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text qualified as T

import Core.Http (getPaginated)
import Core.Json (jArray, jText, lastSeg, parseTime)
import Core.Types

cloudRunModule :: ServiceModule
cloudRunModule =
  ServiceModule
    { smId = "run"
    , smTitle = "Cloud Run"
    , smViews = [servicesView]
    , smQueryViews = []
    , smApis = ["run.googleapis.com"]
    }

servicesView :: ResourceView
servicesView =
  ResourceView
    { rvId = "run.services"
    , rvTitle = "Cloud Run Services"
    , rvAliases = ["run", "cloudrun", "crs"]
    , rvColumns =
        [ Column "NAME" (Fixed 24)
        , Column "REGION" (Fixed 16)
        , Column "READY" (Fixed 8)
        , Column "URI" Expand
        , Column "UPDATED" (Fixed 8)
        ]
    , rvFetch = \ctx -> do
        -- locations/- 一次列出所有 region
        pages <-
          getPaginated
            ctx
            ( "https://run.googleapis.com/v2/projects/"
                <> gcProject ctx
                <> "/locations/-/services?pageSize=100"
            )
        pure (parseServicePages <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r)) -- v2 list 已回完整資源
    , rvActions = []
    , rvPollSec = Just 60
    , rvDetailSchema =
        Just (DetailSchema ["name", "uri", "terminalCondition", "latestReadyRevision", "updateTime"])
    , rvDrill = Nothing
    }

parseServicePages :: [Value] -> [Row]
parseServicePages = concatMap (maybe [] (mapMaybe svcRow) . jArray ["services"])
  where
    svcRow v = do
      fullName <- jText ["name"] v -- projects/p/locations/REGION/services/NAME
      let name = lastSeg fullName
          region = regionOf fullName
          uri = fromMaybe "-" (jText ["uri"] v)
          ready = readyCell (jText ["terminalCondition", "state"] v)
          updated =
            maybe (CellText "-") CellTime (jText ["updateTime"] v >>= parseTime)
      pure
        Row
          { rowKey = fullName
          , rowCells = [CellText name, CellText region, ready, CellText uri, updated]
          , rowRaw = v
          }
    regionOf full = case T.splitOn "/" full of
      (_ : _ : _ : region : _) -> region
      _ -> "-"
    readyCell = \case
      Just "CONDITION_SUCCEEDED" -> CellStatus StOk "Ready"
      Just "CONDITION_FAILED" -> CellStatus StErr "Failed"
      Just "CONDITION_RECONCILING" -> CellStatus StPending "Deploy"
      _ -> CellStatus StPending "…"
