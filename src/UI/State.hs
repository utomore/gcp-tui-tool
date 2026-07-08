-- | UI 狀態型別與純函式。網路 IO 一律在 UI.Events 的 worker 中進行。
module UI.State
  ( GcpEvent (..)
  , Job (..)
  , Name (..)
  , Mode (..)
  , PaletteState (..)
  , PaletteItem (..)
  , PaletteKind (..)
  , ProjectList (..)
  , Screen (..)
  , DetailState (..)
  , QueryState (..)
  , VStatus (..)
  , ViewData (..)
  , St (..)
  , emptyViewData
  , newDetail
  , newQueryState
  , mkList
  , rebuildList
  , filterRows
  , cellSearchText
  , topScreen
  , replaceTop
  , screenViewId
  , paletteItems
  , paletteSigil
  , isPaletteSigil
  , rankItems
  , fuzzyScore
  , findView
  ) where

import Brick.BChan (BChan)
import Brick.Widgets.Edit qualified as E
import Brick.Widgets.List qualified as L
import Control.Applicative ((<|>))
import Control.Concurrent (ThreadId)
import Data.Aeson qualified as A
import Data.List (sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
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
  | ProjectsDone (Either GcpError [Text]) -- ^ 專案清單載入完成（命令選單 % 模式用）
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
  | DetailSearchEd
  deriving (Eq, Ord, Show)

data Mode
  = MNormal
  | MPalette PaletteState
  | MFilter (E.Editor Text Name)

-- | 命令選單（VSCode Ctrl-P 風格）狀態。
-- plSigil 為目前模式符號（: > @ %），只顯示於輸入列左側提示；
-- plEditor 只存過濾字串（不含符號），避免符號重複顯示。
data PaletteState = PaletteState
  { plSigil :: Char -- ^ 目前模式：: 模組、> 指令、@ 動作、% 專案
  , plEditor :: E.Editor Text Name -- ^ 過濾字串（不含引導符號）
  , plSel :: Int -- ^ 反白候選在 paletteItems 結果中的索引
  }

-- | 候選項目類別，決定 Enter 時的行為。
data PaletteKind = PKView | PKQuery | PKCmd | PKAction | PKProject
  deriving (Eq, Show)

-- | 專案清單載入狀態（命令選單 % 專案模式用；懶載入）。
data ProjectList
  = PLUnloaded
  | PLLoading
  | PLReady [Text]
  | PLFailed Text
  deriving (Eq, Show)

-- | 命令選單的一個候選項目（純資料，供渲染與分派共用）。
data PaletteItem = PaletteItem
  { piKind :: PaletteKind
  , piId :: Text -- ^ 分派用的識別（rvId/qvId、指令 token、或 action 鍵）
  , piLabel :: Text -- ^ 主要顯示文字
  , piHint :: Text -- ^ 次要說明（標題／別名／提示）
  }
  deriving (Eq, Show)

data Screen
  = ScrTable Text (L.List Name Row) Text -- ^ viewId、列表、過濾字串
  | ScrDetail DetailState
  | ScrConfirm Text Action Row -- ^ 待確認的危險操作
  | ScrQuery QueryView QueryState -- ^ 查詢型畫面（logs、metrics）
  | ScrHelp
  | ScrQuitConfirm -- ^ 離開前的確認對話框

-- | Detail 畫面狀態：JSON 內容、raw/樹狀模式、頁內搜尋。
data DetailState = DetailState
  { dtVid :: Text
  , dtRow :: Row
  , dtContent :: A.Value -- ^ 目前顯示的 JSON（列表快取或 describe 補完）
  , dtRaw :: Bool -- ^ True = 原始 JSON、False = 樹狀
  , dtSearchEd :: Maybe (E.Editor Text Name) -- ^ Just = 搜尋輸入列開啟中
  , dtQuery :: Text -- ^ 已送出的搜尋字串（空 = 無搜尋）
  , dtMatches :: [Int] -- ^ 命中行索引（與顯示行一致）
  , dtCursor :: Int -- ^ 目前命中（dtMatches 的索引）
  }

newDetail :: Text -> Row -> A.Value -> DetailState
newDetail vid row content = DetailState vid row content False Nothing "" [] 0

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
  , stViews :: Map Text ResourceView -- ^ 靜態註冊（palette/help）
  , stDrilled :: Map Text ResourceView -- ^ 動態鑽入產生的子 view（keyed by rvId）
  , stQueries :: Map Text QueryView
  , stAliases :: Map Text Text
  , stScreens :: [Screen] -- ^ 導航堆疊，恆非空
  , stData :: Map Text ViewData
  , stInFlight :: Map Text Job -- ^ key = viewId 或 viewId#desc
  , stGen :: Map Text Int -- ^ 每個 view 目前有效的 fetch 世代
  , stMode :: Mode
  , stMsg :: Maybe (Bool, Text) -- ^ (是否為錯誤, 訊息)
  , stProjects :: ProjectList -- ^ 命令選單 % 模式的專案清單（懶載入快取）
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

-- | 以空白分隔的多個關鍵字過濾（逐層 AND）：每個關鍵字都必須命中某欄位，
-- 才保留該列。這讓「先搜一次、再對結果疊加下一個關鍵字」＝ nested 過濾。
-- 各關鍵字可命中不同欄位（整列合併成一個 haystack 比對）。
filterRows :: Text -> [Row] -> [Row]
filterRows flt rows
  | null tokens = rows
  | otherwise = filter matchAll rows
  where
    tokens = T.words (T.toLower flt)
    matchAll r =
      let hay = T.toLower (T.unwords (map cellSearchText (rowCells r)))
       in all (`T.isInfixOf` hay) tokens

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

-- | 是否為命令選單的引導符號：`:` 模組、`>` 指令、`@` 動作、`%` 專案。
isPaletteSigil :: Char -> Bool
isPaletteSigil c = c `elem` ("%:@>" :: String)

-- | 解析文字開頭的引導符號（供測試／外部解析用）。
-- 無引導符號時預設為模組模式（等同 `:`）。回傳 (引導符號, 去除符號後的過濾字串)。
paletteSigil :: Text -> (Char, Text)
paletteSigil t = case T.uncons (T.stripStart t) of
  Just (c, rest) | isPaletteSigil c -> (c, T.stripStart rest)
  _ -> (':', T.stripStart t)

-- | 依模式符號與過濾字串產生排序後的候選清單。
paletteItems :: St -> Char -> Text -> [PaletteItem]
paletteItems st sig flt = rankItems (T.stripStart flt) base
  where
    base = case sig of
      '>' -> commandItems
      '@' -> actionItems st
      '%' -> projectItems st
      _ -> moduleItems st

-- | 以模糊比對過濾並排序候選（空過濾字串則原序全列）。
rankItems :: Text -> [PaletteItem] -> [PaletteItem]
rankItems flt items
  | T.null flt = items
  | otherwise =
      map snd . sortOn fst $
        [ ((score, T.length (piLabel it)), it)
        | it <- items
        , Just score <- [fuzzyScore flt (piLabel it <> " " <> piHint it)]
        ]

-- | 模糊子序列比對：needle 為 haystack 的（不分大小寫）子序列時回傳分數，
-- 分數為被略過的字元數總和（越小越貼近、前綴命中為 0），否則 Nothing。
fuzzyScore :: Text -> Text -> Maybe Int
fuzzyScore needle haystack
  | T.null n = Just 0
  | otherwise = go n (T.toLower haystack) 0
  where
    n = T.toLower needle
    go nn hh acc = case T.uncons nn of
      Nothing -> Just acc
      Just (c, ncs) -> case T.findIndex (== c) hh of
        Nothing -> Nothing
        Just j -> go ncs (T.drop (j + 1) hh) (acc + j)

-- | 所有可切換的模組（ResourceView + QueryView）。
moduleItems :: St -> [PaletteItem]
moduleItems st =
  [ PaletteItem PKView (rvId v) (rvId v) (rvTitle v <> aliasHint (rvAliases v))
  | v <- Map.elems (stViews st)
  ]
    <> [ PaletteItem PKQuery (qvId q) (qvId q) (qvTitle q <> aliasHint (qvAliases q))
       | q <- Map.elems (stQueries st)
       ]

aliasHint :: [Text] -> Text
aliasHint [] = ""
aliasHint as = "  (" <> T.intercalate " " as <> ")"

-- | 可切換的專案（懶載入；未載入完成時為空，UI 另顯示載入/失敗狀態）。
projectItems :: St -> [PaletteItem]
projectItems st = case stProjects st of
  PLReady ps ->
    [ PaletteItem PKProject p p (if p == cur then "← 目前" else "")
    | p <- ps
    ]
  _ -> []
  where
    cur = gcProject (stCtx st)

-- | 全域指令。
commandItems :: [PaletteItem]
commandItems =
  [ PaletteItem PKCmd "refresh" "refresh" "刷新目前畫面"
  , PaletteItem PKCmd "help" "help" "顯示快捷鍵說明"
  , PaletteItem PKCmd "quit" "quit" "離開程式"
  ]

-- | 目前表格 view 上可執行的動作（唯讀模式下為空）。
actionItems :: St -> [PaletteItem]
actionItems st = case topScreen st of
  ScrTable vid _ _
    | not (gcReadOnly (stCtx st))
    , Just rv <- findView st vid ->
        [ PaletteItem
            PKAction
            (T.singleton (actKey a))
            (actName a)
            ("鍵 " <> T.singleton (actKey a) <> if actDanger a then " · 需確認" else "")
        | a <- rvActions rv
        ]
  _ -> []

-- | 依 id 找 ResourceView：先查動態鑽入的，再查靜態註冊的。
findView :: St -> Text -> Maybe ResourceView
findView st vid = Map.lookup vid (stDrilled st) <|> Map.lookup vid (stViews st)

-- | 目前畫面對應的 viewId（Help / Query 無）。
screenViewId :: Screen -> Maybe Text
screenViewId = \case
  ScrTable vid _ _ -> Just vid
  ScrDetail dt -> Just (dtVid dt)
  ScrConfirm vid _ _ -> Just vid
  ScrQuery _ _ -> Nothing
  ScrHelp -> Nothing
  ScrQuitConfirm -> Nothing
