-- | 模組唯一註冊點（架構文件 §4.4）。新增服務模組時只改這個檔案。
module Core.Registry
  ( allModules
  , Index (..)
  , buildIndex
  , globalKeys
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T

import Core.Types
import Services.ArtifactRegistry qualified as ArtifactRegistry
import Services.BigQuery qualified as BigQuery
import Services.CloudBuild qualified as CloudBuild
import Services.CloudFunctions qualified as CloudFunctions
import Services.CloudRun qualified as CloudRun
import Services.CloudSQL qualified as CloudSQL
import Services.Compute qualified as Compute
import Services.LoadBalancing qualified as LoadBalancing
import Services.Logging qualified as Logging
import Services.Monitoring qualified as Monitoring
import Services.Network qualified as Network

allModules :: [ServiceModule]
allModules =
  [ Compute.computeModule
  , Network.networkModule
  , LoadBalancing.loadBalancingModule
  , CloudSQL.cloudSqlModule
  , CloudRun.cloudRunModule
  , CloudFunctions.cloudFunctionsModule
  , ArtifactRegistry.artifactRegistryModule
  , CloudBuild.cloudBuildModule
  , BigQuery.bigqueryModule
  , Logging.loggingModule
  , Monitoring.monitoringModule
  ]

-- | UI 保留的全域鍵；模組 Action 不得占用（啟動時 fail-fast）。
globalKeys :: [Char]
globalKeys = "qr:/?jkgGi%"

data Index = Index
  { ixViews :: Map Text ResourceView -- ^ rvId → view
  , ixQueries :: Map Text QueryView -- ^ qvId → query view
  , ixAliases :: Map Text Text -- ^ alias / id → rvId 或 qvId
  , ixModules :: [ServiceModule]
  }

-- | 展開所有模組並驗證：id 唯一（views 與 queries 共用命名空間）、
-- 別名唯一、Action 鍵不撞全域鍵。
buildIndex :: Either Text Index
buildIndex = do
  let views = concatMap smViews allModules
      queries = concatMap smQueryViews allModules
  vmap <- insertUnique "rvId" [(rvId v, v) | v <- views]
  qmap <- insertUnique "qvId" [(qvId q, q) | q <- queries]
  amap <-
    insertUnique "alias" $
      [(a, rvId v) | v <- views, a <- rvId v : rvAliases v]
        <> [(a, qvId q) | q <- queries, a <- qvId q : qvAliases q]
  mapM_ checkActions views
  pure (Index vmap qmap amap allModules)
  where
    insertUnique :: Text -> [(Text, a)] -> Either Text (Map Text a)
    insertUnique what = foldl step (Right Map.empty)
      where
        step acc (k, v) = do
          m <- acc
          if Map.member k m
            then Left ("Registry 錯誤：重複的 " <> what <> "「" <> k <> "」")
            else Right (Map.insert k v m)
    checkActions v =
      case [actKey a | a <- rvActions v, actKey a `elem` globalKeys] of
        [] -> Right ()
        ks ->
          Left
            ( "Registry 錯誤：view「"
                <> rvId v
                <> "」的 Action 快捷鍵與全域鍵衝突："
                <> T.pack ks
            )
