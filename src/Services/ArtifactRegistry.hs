-- | Artifact Registry 模組（v1）：容器/套件儲存庫列表。
module Services.ArtifactRegistry
  ( artifactRegistryModule
  , parseRepositories
  , parsePackages
  ) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Monad (void)
import Data.Aeson (Value)
import Data.Either (partitionEithers)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T

import Core.Error (GcpError)
import Core.Fmt (fmtBytes)
import Core.Http (getPaginated)
import Core.Json (jArray, jNum, jText, lastSeg, parseTime)
import Core.Types

artifactRegistryModule :: ServiceModule
artifactRegistryModule =
  ServiceModule
    { smId = "artifactregistry"
    , smTitle = "Artifact Registry"
    , smViews = [repositoriesView]
    , smQueryViews = []
    , smApis = ["artifactregistry.googleapis.com"]
    }

repositoriesView :: ResourceView
repositoriesView =
  ResourceView
    { rvId = "artifactregistry.repositories"
    , rvTitle = "Artifact Registry Repositories"
    , rvAliases = ["ar", "repos", "repositories", "gar"]
    , rvColumns =
        [ Column "NAME" Expand
        , Column "FORMAT" (Fixed 10)
        , Column "MODE" (Fixed 10)
        , Column "LOCATION" (Fixed 16)
        , Column "SIZE" (Fixed 10)
        , Column "UPDATED" (Fixed 8)
        ]
    , rvFetch = fetchRepositories
    , rvDescribe = \_ r -> pure (Right (rowRaw r)) -- list 已回完整資源
    , rvActions = []
    , rvPollSec = Nothing -- 儲存庫很少變動
    , rvDetailSchema =
        Just (DetailSchema ["name", "format", "mode", "sizeBytes", "description", "createTime", "updateTime"])
    , rvDrill = Just (Drill "packages" packagesForRepo) -- Enter → 該 repo 內的套件 / 映像檔
    }

-- Packages / images（由 repository 鑽入）--------------------------------------

-- | 由 repo 列鑽入其套件（Docker repo 即映像檔名稱）。
packagesForRepo :: Row -> ResourceView
packagesForRepo repo =
  ResourceView
    { rvId = "artifactregistry.packages@" <> full
    , rvTitle = "Packages · " <> lastSeg full
    , rvAliases = []
    , rvColumns =
        [ Column "PACKAGE" Expand
        , Column "CREATED" (Fixed 8)
        , Column "UPDATED" (Fixed 8)
        ]
    , rvFetch = \ctx -> do
        pages <-
          getPaginated
            ctx
            ("https://artifactregistry.googleapis.com/v1/" <> full <> "/packages?pageSize=300")
        pure (parsePackages <$> pages)
    , rvDescribe = \_ r -> pure (Right (rowRaw r))
    , rvActions = []
    , rvPollSec = Nothing
    , rvDetailSchema = Just (DetailSchema ["name", "createTime", "updateTime"])
    , rvDrill = Nothing
    }
  where
    full = fromMaybe "?" (jText ["name"] (rowRaw repo))

parsePackages :: [Value] -> [Row]
parsePackages = concatMap (maybe [] (mapMaybe pkgRow) . jArray ["packages"])
  where
    pkgRow v = do
      full <- jText ["name"] v -- …/packages/PKG（Docker 路徑會 URL-encode）
      let name = T.replace "%2F" "/" (lastSeg full)
          created = maybe (CellText "-") CellTime (jText ["createTime"] v >>= parseTime)
          updated = maybe (CellText "-") CellTime (jText ["updateTime"] v >>= parseTime)
      pure
        Row
          { rowKey = full
          , rowCells = [CellText name, created, updated]
          , rowRaw = v
          }

arBase :: Text -> Text
arBase proj = "https://artifactregistry.googleapis.com/v1/projects/" <> proj

-- | Artifact Registry v1 的 repositories.list 不支援 locations/- 萬用字元，
-- 需逐 location 查詢。先列出所有 location，再並行 fan-out 合併結果。
fetchRepositories :: GcpContext -> IO (Either GcpError [Row])
fetchRepositories ctx = do
  elocs <- getPaginated ctx (arBase (gcProject ctx) <> "/locations")
  case elocs of
    Left e -> pure (Left e)
    Right locPages -> do
      let locs = concatMap (mapMaybe (jText ["locationId"]) . fromMaybe [] . jArray ["locations"]) locPages
      perLoc <- mapConcurrently (fetchLoc ctx) locs
      let (errs, oks) = partitionEithers perLoc
      pure $ case (oks, errs) of
        ([], e : _) -> Left e -- 全數失敗才報錯
        _ -> Right (concatMap parseRepositories oks)
  where
    fetchLoc c loc =
      getPaginated c (arBase (gcProject c) <> "/locations/" <> loc <> "/repositories?pageSize=200")

-- | 簡易並行 map：一次 forkIO 全部、逐一收回（IO 皆回 Either，不會逸出例外）。
mapConcurrently :: (a -> IO b) -> [a] -> IO [b]
mapConcurrently f xs = do
  mvars <- mapM start xs
  mapM takeMVar mvars
  where
    start x = do
      mv <- newEmptyMVar
      void (forkIO (f x >>= putMVar mv))
      pure mv

parseRepositories :: [Value] -> [Row]
parseRepositories = concatMap (maybe [] (mapMaybe repoRow) . jArray ["repositories"])
  where
    repoRow v = do
      full <- jText ["name"] v -- projects/p/locations/LOC/repositories/NAME
      let name = lastSeg full
          loc = locationOf full
          format = fromMaybe "-" (jText ["format"] v)
          mode = shortMode (jText ["mode"] v)
          size = maybe (CellText "-") (CellText . fmtBytes) (jNum ["sizeBytes"] v)
          updated = maybe (CellText "-") CellTime (jText ["updateTime"] v >>= parseTime)
      pure
        Row
          { rowKey = full
          , rowCells =
              [ CellText name
              , CellText format
              , mode
              , CellText loc
              , size
              , updated
              ]
          , rowRaw = v
          }
    -- projects/p/locations/LOC/repositories/NAME → LOC
    locationOf full = case T.splitOn "/" full of
      (_ : _ : _ : loc : _) -> loc
      _ -> "-"
    shortMode = \case
      Just "STANDARD_REPOSITORY" -> CellText "STANDARD"
      Just "REMOTE_REPOSITORY" -> CellStatus StPending "REMOTE"
      Just "VIRTUAL_REPOSITORY" -> CellStatus StPending "VIRTUAL"
      Just other -> CellText other
      Nothing -> CellText "-"
