-- | Cloud Run functions（Cloud Functions API v2）模組。
-- 註：Cloud Run *services*（run.services）在 Services.CloudRun；此為 functions，兩者不同。
module Services.CloudFunctions
  ( cloudFunctionsModule
  , parseFunctions
  ) where

import Data.Aeson (Value)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

import Core.Http (getPaginated)
import Core.Json (jArray, jText, lastSeg, parseTime)
import Core.Types

cloudFunctionsModule :: ServiceModule
cloudFunctionsModule =
  ServiceModule
    { smId = "cloudfunctions"
    , smTitle = "Cloud Run functions"
    , smViews = [functionsView]
    , smQueryViews = []
    , smApis = ["cloudfunctions.googleapis.com"]
    }

functionsView :: ResourceView
functionsView =
  ResourceView
    { rvId = "cloudfunctions.functions"
    , rvTitle = "Cloud Run functions"
    , rvAliases = ["functions", "fn", "func", "gcf"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "GEN" (Fixed 5)
        , Column "RUNTIME" (Fixed 14)
        , Column "REGION" (Fixed 14)
        , Column "STATE" (Fixed 11)
        , Column "UPDATED" (Fixed 8)
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            ( "https://cloudfunctions.googleapis.com/v2/projects/"
                <> gcProject ctx
                <> "/locations/-/functions?pageSize=100"
            )
        pure (parseFunctions <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Just 60
    , rvDetailSchema =
        Just (DetailSchema ["name", "state", "environment", "serviceConfig", "buildConfig", "updateTime"])
    , rvDrill = Nothing
    }

parseFunctions :: [Value] -> [Row]
parseFunctions = concatMap (maybe [] (mapMaybe fnRow) . jArray ["functions"])
  where
    fnRow v = do
      full <- jText ["name"] v -- projects/p/locations/REGION/functions/NAME
      let name = lastSeg full
          region = regionOf full
          gen = case jText ["environment"] v of
            Just "GEN_2" -> "2"
            Just "GEN_1" -> "1"
            _ -> "-"
          runtime = fromMaybe "-" (jText ["buildConfig", "runtime"] v)
          state = fromMaybe "UNKNOWN" (jText ["state"] v)
          updated = maybe (CellText "-") CellTime (jText ["updateTime"] v >>= parseTime)
      pure
        Row
          { rowKey = full
          , rowCells =
              [ CellText name
              , CellText gen
              , CellText runtime
              , CellText region
              , CellStatus (stateKind state) state
              , updated
              ]
          , rowRaw = v
          }
    regionOf full = case T.splitOn "/" full of
      (_ : _ : _ : region : _) -> region
      _ -> "-"

stateKind :: Text -> StatusKind
stateKind = \case
  "ACTIVE" -> StOk
  "DEPLOYING" -> StPending
  "DELETING" -> StPending
  "FAILED" -> StErr
  _ -> StWarn
