-- | Cloud SQL 模組（SQL Admin API v1）：實例列表（Enter 鑽入資料庫）。
module Services.CloudSQL
  ( cloudSqlModule
  , parseInstances
  , parseDatabases
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value)
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Text (Text)

import Core.Http (getPaginated)
import Core.Json (jArray, jText)
import Core.Types

cloudSqlModule :: ServiceModule
cloudSqlModule =
  ServiceModule
    { smId = "cloudsql"
    , smTitle = "Cloud SQL"
    , smViews = [instancesView]
    , smQueryViews = []
    , smApis = ["sqladmin.googleapis.com"]
    }

instancesView :: ResourceView
instancesView =
  ResourceView
    { rvId = "cloudsql.instances"
    , rvTitle = "Cloud SQL Instances"
    , rvAliases = ["sql", "cloudsql", "sqlinstances"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "VERSION" (Fixed 16)
        , Column "TIER" (Fixed 18)
        , Column "REGION" (Fixed 14)
        , Column "STATE" (Fixed 14)
        , Column "IP" (Fixed 16)
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            ( "https://sqladmin.googleapis.com/v1/projects/"
                <> gcProject ctx
                <> "/instances"
            )
        pure (parseInstances <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Just 60
    , rvDetailSchema =
        Just (DetailSchema ["name", "state", "databaseVersion", "region", "settings", "ipAddresses"])
    , rvDrill = Just (Drill "databases" databasesForInstance)
    }

parseInstances :: [Value] -> [Row]
parseInstances = concatMap (maybe [] (mapMaybe instRow) . jArray ["items"])
  where
    instRow v = do
      name <- jText ["name"] v
      let version = fromMaybe "-" (jText ["databaseVersion"] v)
          tier = fromMaybe "-" (jText ["settings", "tier"] v)
          region = fromMaybe "-" (jText ["region"] v)
          state = fromMaybe "UNKNOWN" (jText ["state"] v)
          ip = fromMaybe "-" (primaryIp v)
      pure
        Row
          { rowKey = name
          , rowCells =
              [ CellText name
              , CellText version
              , CellText tier
              , CellText region
              , CellStatus (stateKind state) state
              , CellText ip
              ]
          , rowRaw = v
          }
    -- 取 PRIMARY IP，若無則取第一個 ipAddresses
    primaryIp v = case jArray ["ipAddresses"] v of
      Just addrs ->
        let primary = listToMaybe [a | a <- addrs, jText ["type"] a == Just "PRIMARY"]
         in (primary >>= jText ["ipAddress"])
              <|> (listToMaybe addrs >>= jText ["ipAddress"])
      Nothing -> Nothing

stateKind :: Text -> StatusKind
stateKind = \case
  "RUNNABLE" -> StOk
  "PENDING_CREATE" -> StPending
  "MAINTENANCE" -> StWarn
  "SUSPENDED" -> StWarn
  "FAILED" -> StErr
  _ -> StWarn

-- Databases（由 instance 鑽入）------------------------------------------------

databasesForInstance :: Row -> ResourceView
databasesForInstance inst =
  ResourceView
    { rvId = "cloudsql.databases@" <> name
    , rvTitle = "Cloud SQL Databases · " <> name
    , rvAliases = []
    , rvColumns =
        [ Column "DATABASE" Expand
        , Column "CHARSET" (Fixed 16)
        , Column "COLLATION" (Fixed 22)
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            ( "https://sqladmin.googleapis.com/v1/projects/"
                <> gcProject ctx
                <> "/instances/"
                <> name
                <> "/databases"
            )
        pure (parseDatabases <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema = Just (DetailSchema ["name", "charset", "collation"])
    , rvDrill = Nothing
    }
  where
    name = fromMaybe "?" (jText ["name"] (rowRaw inst))

parseDatabases :: [Value] -> [Row]
parseDatabases = concatMap (maybe [] (mapMaybe dbRow) . jArray ["items"])
  where
    dbRow v = do
      name <- jText ["name"] v
      let charset = fromMaybe "-" (jText ["charset"] v)
          collation = fromMaybe "-" (jText ["collation"] v)
      pure
        Row
          { rowKey = name
          , rowCells = [CellText name, CellText charset, CellText collation]
          , rowRaw = v
          }
