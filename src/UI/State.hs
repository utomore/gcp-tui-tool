-- | UI 狀態型別與純函式。網路 IO 一律在 UI.Events 的 worker 中進行。
module UI.State
  ( GcpEvent (..)
  , Job (..)
  , Name (..)
  , Mode (..)
  , Screen (..)
  , QueryState (..)
  , VStatus (..)
  , ViewData (..)
  , St (..)
  , emptyViewData
  , newQueryState
  , mkList
  , rebuildList
  , filterRows
  , cellSearchText
  , topScreen
  , replaceTop
  , screenViewId
  ) where

import Brick.BChan (BChan)
import Brick.Widgets.Edit qualified as E
import Brick.Widgets.List qualified as L
import Control.Concurrent (ThreadId)
import Data.Aeson qualified as A
import Data.Map.Strict (Map)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Vector qualified as V

import Core.Error (GcpError)
import Core.Types

-- | 背景 worker 送回 UI 的事件。
data GcpEvent
  = FetchDone Text Int (Either GcpError [Row]) -- ^ viewId、世代編號、結果
  | ActionDone Text Text (Either GcpError Text) -- ^ viewId、action 名、結果
  | QueryDone Text (Either GcpError [Row]) -- ^ qvId + 查詢結果
  | AssistDone Text (Either GcpError Text) -- ^ qvId + LLM 產生的查詢語法
  | DescribeDone Text Text (Either GcpError A.Value) -- ^ viewId、rowKey、完整資源
  | Tick UTCTime

-- | 進行中的背景工作（watchdog 逾時終止用）。
data Job = Job
  { jobGen :: Int -- ^ 世代編號；過期 FetchDone 直接丟棄
  , jobStart :: UTCTime
  , jobTid :: ThreadId
  }

data Name
  = TableName
  | RowClick Int
  | PaletteEd
  | FilterEd
  | QueryEd
  | QueryList
  | DetailVP
  deriving (Eq, Ord, Show)

data Mode
  = MNormal
  | MPalette (E.Editor Text Name)
  | MFilter (E.Editor Text Name)

data Screen
  = ScrTable Text (L.List Name Row) Text -- ^ viewId、列表、過濾字串
  | ScrDetail Text Row A.Value Bool -- ^ viewId、列、顯示內容、raw JSON 模式
  | ScrConfirm Text Action Row -- ^ 待確認的危險操作
  | ScrQuery QueryView QueryState -- ^ 查詢型畫面（logs、metrics）
  | ScrHelp

-- | 查詢畫面的內部狀態。
data QueryState = QueryState
  { qsEditor :: E.Editor Text Name
  , qsList :: L.List Name Row
  , qsFocusInput :: Bool
  , qsNlMode :: Bool -- ^ Ctrl-A：輸入視為自然語言，交給 AssistProvider
  , qsBusy :: Maybe Text -- ^ Just = 有背景查詢/AI 產生進行中
  , qsStarted :: Maybe (UTCTime, ThreadId) -- ^ 進行中 worker（watchdog 用）
  , qsLastQuery :: Maybe Text -- ^ 上次成功送出的查詢（r 重跑用）
  }

newQueryState :: QueryState
newQueryState =
  QueryState
    { qsEditor = E.editorText QueryEd (Just 1) ""
    , qsList = L.list QueryList mempty 1
    , qsFocusInput = True
    , qsNlMode = False
    , qsBusy = Nothing
    , qsStarted = Nothing
    , qsLastQuery = Nothing
    }

data VStatus = VLoading | VReady | VFailed GcpError

data ViewData = ViewData
  { vdRows :: [Row]
  , vdFetchedAt :: Maybe UTCTime
  , vdStatus :: VStatus
  }

emptyViewData :: ViewData
emptyViewData = ViewData [] Nothing VLoading

data St = St
  { stCtx :: GcpContext
  , stChan :: BChan GcpEvent
  , stViews :: Map Text ResourceView
  , stQueries :: Map Text QueryView
  , stAliases :: Map Text Text
  , stScreens :: [Screen] -- ^ 導航堆疊，恆非空
  , stData :: Map Text ViewData
  , stInFlight :: Map Text Job -- ^ key = viewId 或 viewId#desc
  , stGen :: Map Text Int -- ^ 每個 view 目前有效的 fetch 世代
  , stMode :: Mode
  , stMsg :: Maybe (Bool, Text) -- ^ (是否為錯誤, 訊息)
  , stNow :: UTCTime
  }

-- | 依過濾字串建新列表。
mkList :: Text -> [Row] -> L.List Name Row
mkList flt rows = L.list TableName (V.fromList (filterRows flt rows)) 1

-- | 以新資料重建列表，保留目前選取位置（夾到範圍內）。
rebuildList :: Text -> [Row] -> L.List Name Row -> L.List Name Row
rebuildList flt rows old =
  let vec = V.fromList (filterRows flt rows)
      sel
        | V.null vec = Nothing
        | otherwise = Just (min (V.length vec - 1) (maybe 0 fst (L.listSelectedElement old)))
   in L.listReplace vec sel old

filterRows :: Text -> [Row] -> [Row]
filterRows flt rows
  | T.null flt = rows
  | otherwise = filter match rows
  where
    needle = T.toLower flt
    match r = any (T.isInfixOf needle . T.toLower . cellSearchText) (rowCells r)

cellSearchText :: Cell -> Text
cellSearchText = \case
  CellText t -> t
  CellStatus _ t -> t
  CellTime _ -> ""
  CellSpark _ -> ""

topScreen :: St -> Screen
topScreen st = case stScreens st of
  (s : _) -> s
  [] -> ScrHelp -- 不變式：不會發生

replaceTop :: Screen -> St -> St
replaceTop s st = case stScreens st of
  (_ : rest) -> st {stScreens = s : rest}
  [] -> st {stScreens = [s]}

-- | 目前畫面對應的 viewId（Help / Query 無）。
screenViewId :: Screen -> Maybe Text
screenViewId = \case
  ScrTable vid _ _ -> Just vid
  ScrDetail vid _ _ _ -> Just vid
  ScrConfirm vid _ _ -> Just vid
  ScrQuery _ _ -> Nothing
  ScrHelp -> Nothing
