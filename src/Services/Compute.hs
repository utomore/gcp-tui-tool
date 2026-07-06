-- | Compute Engine 模組。依架構文件 §4.3：
-- 純解析函式 parseInstancePages 獨立匯出供 golden test 使用。
module Services.Compute
  ( computeModule
  , parseInstancePages
  ) where

import Data.Aeson (Value, object)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)

import Core.Error (GcpError (..))
import Core.Http (getJSON, getPaginated, postJSON)
import Core.Json (jArray, jIx, jObject, jText, jVal, lastSeg, parseTime)
import Core.Types

computeModule :: ServiceModule
computeModule =
  ServiceModule
    { smId = "compute"
    , smTitle = "Compute Engine"
    , smViews = [instancesView]
    , smQueryViews = []
    , smApis = ["compute.googleapis.com"]
    }

instancesView :: ResourceView
instancesView =
  ResourceView
    { rvId = "compute.instances"
    , rvTitle = "VM Instances"
    , rvAliases = ["vm", "vms", "instances", "ce"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "ZONE" (Fixed 16)
        , Column "MACHINE" (Fixed 16)
        , Column "STATUS" (Fixed 12)
        , Column "INTERNAL" (Fixed 15)
        , Column "EXTERNAL" (Fixed 15)
        , Column "AGE" (Fixed 6)
        ]
    , rvFetch = \ctx -> do
        -- aggregatedList 一次跨所有 zone；fields 只取列表需要的欄位減量，
        -- 完整 JSON 由 rvDescribe（GET selfLink）補上
        pages <-
          getPaginated
            ctx
            ( "https://compute.googleapis.com/compute/v1/projects/"
                <> gcProject ctx
                <> "/aggregated/instances?maxResults=500"
                <> "&fields=nextPageToken,items/*/instances("
                <> "name,zone,machineType,status,creationTimestamp,selfLink,"
                <> "networkInterfaces(networkIP,accessConfigs/natIP))"
            )
        pure (parseInstancePages <$> pages)
    , rvDescribe = \ctx r -> case jText ["selfLink"] (rowRaw r) of
        Just url -> getJSON ctx url -- 完整 instance JSON
        Nothing -> pure (Right (rowRaw r))
    , rvActions =
        [ Action 's' "start" False (instanceVerb "start")
        , Action 'S' "stop" True (instanceVerb "stop")
        ]
    , rvPollSec = Just 45
    , rvDetailSchema =
        Just (DetailSchema ["name", "status", "zone", "machineType", "networkInterfaces", "disks", "creationTimestamp"])
    , rvDrill = Nothing
    }

parseInstancePages :: [Value] -> [Row]
parseInstancePages = concatMap pageRows
  where
    pageRows p = case jObject ["items"] p of
      Nothing -> []
      Just km -> concatMap zoneRows (KM.elems km)
    zoneRows z = maybe [] (mapMaybe instRow) (jArray ["instances"] z)

instRow :: Value -> Maybe Row
instRow v = do
  name <- jText ["name"] v
  let zone = maybe "-" lastSeg (jText ["zone"] v)
      machine = maybe "-" lastSeg (jText ["machineType"] v)
      status = fromMaybe "UNKNOWN" (jText ["status"] v)
      nic0 = jVal ["networkInterfaces"] v >>= jIx 0
      internal = fromMaybe "-" (nic0 >>= jText ["networkIP"])
      external = fromMaybe "-" (nic0 >>= jVal ["accessConfigs"] >>= jIx 0 >>= jText ["natIP"])
      age = maybe (CellText "-") CellTime (jText ["creationTimestamp"] v >>= parseTime)
  pure
    Row
      { rowKey = fromMaybe name (jText ["selfLink"] v)
      , rowCells =
          [ CellText name
          , CellText zone
          , CellText machine
          , CellStatus (statusKind status) status
          , CellText internal
          , CellText external
          , age
          ]
      , rowRaw = v
      }

statusKind :: Text -> StatusKind
statusKind = \case
  "RUNNING" -> StOk
  "TERMINATED" -> StWarn -- 已停止
  "SUSPENDED" -> StWarn
  "PROVISIONING" -> StPending
  "STAGING" -> StPending
  "STOPPING" -> StPending
  "SUSPENDING" -> StPending
  "REPAIRING" -> StPending
  _ -> StErr

instanceVerb :: Text -> GcpContext -> Row -> IO (Either GcpError Text)
instanceVerb verb ctx row = do
  let v = rowRaw row
  case (,) <$> jText ["name"] v <*> (lastSeg <$> jText ["zone"] v) of
    Nothing -> pure (Left (ParseError "資源缺少 name/zone 欄位"))
    Just (name, zone) -> do
      r <-
        postJSON
          ctx
          ( "https://compute.googleapis.com/compute/v1/projects/"
              <> gcProject ctx
              <> "/zones/"
              <> zone
              <> "/instances/"
              <> name
              <> "/"
              <> verb
          )
          (object [])
      pure (fmap (const (verb <> " 已送出：" <> name)) r)
