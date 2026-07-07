-- | 畫面繪製（純函式）。
module UI.Views
  ( drawUI
  ) where

import Brick hiding (Fixed)
import Brick.Widgets.Border (borderWithLabel)
import Brick.Widgets.Center (centerLayer)
import Brick.Widgets.Edit qualified as E
import Brick.Widgets.List qualified as L
import Data.List (intersperse)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime)

import Core.Detail (DLine (..), DVal (..), buildLines, rawLines)
import Core.Error (renderError)
import Core.Fmt (sparkline)
import Core.Json (tshow)
import Core.Types
import UI.State
import UI.Theme

drawUI :: St -> [Widget Name]
drawUI st = overlays <> [mainLayer st]
  where
    overlays = case topScreen st of
      ScrConfirm _ act row -> [confirmLayer act row]
      ScrHelp -> [helpLayer st]
      _ -> []

mainLayer :: St -> Widget Name
mainLayer st =
  vBox
    [ topBar st
    , bodyFor st (baseScreen st)
    , promptLine st
    , statusBar st
    ]

-- Confirm/Help 疊在上一層畫面上，找出堆疊中第一個非 overlay 的畫面。
baseScreen :: St -> Screen
baseScreen st = go (stScreens st)
  where
    go (ScrConfirm {} : rest) = go rest
    go (ScrHelp : rest) = go rest
    go (s : _) = s
    go [] = ScrHelp

bodyFor :: St -> Screen -> Widget Name
bodyFor st = \case
  ScrTable vid l _ -> gridWidget st (maybe [] rvColumns (findView st vid)) l
  ScrDetail dt -> detailBody st dt
  ScrQuery qv qs -> queryBody st qv qs
  s@(ScrConfirm {}) -> bodyFor st s -- 不會發生（baseScreen 已剝離）
  ScrHelp -> emptyWidget

-- 表格 ---------------------------------------------------------------------

-- | 通用表格：ResourceView 與 QueryView 共用。
gridWidget :: St -> [Column] -> L.List Name Row -> Widget Name
gridWidget st cols l = Widget Greedy Greedy $ do
  ctx <- getContext
  let widths = computeWidths (availWidth ctx) cols
  render $
    vBox
      [ withAttr attrHeader (rowLine widths [txt (colName c) | c <- cols])
      , L.renderListWithIndex (drawRow st widths) True l
      ]

drawRow :: St -> [Int] -> Int -> Bool -> Row -> Widget Name
drawRow st widths i _sel row =
  clickable (RowClick i) $
    rowLine widths (map (cellWidget (stNow st)) (rowCells row))

rowLine :: [Int] -> [Widget Name] -> Widget Name
rowLine widths cells =
  padRight Max . hBox . intersperse (txt " ") $
    [hLimit w (padRight Max c) | (w, c) <- zip widths cells]

cellWidget :: UTCTime -> Cell -> Widget Name
cellWidget now = \case
  CellText t -> txt (orDash t)
  CellStatus k t -> withAttr (statusAttr k) (txt (orDash t))
  CellTime t -> withAttr attrDim (txt (relAge now t))
  CellSpark xs -> withAttr attrInfo (txt (orDash (sparkline xs)))
  where
    orDash t = if T.null t then "-" else t

computeWidths :: Int -> [Column] -> [Int]
computeWidths avail cols = map width cols
  where
    gaps = max 0 (length cols - 1)
    fixedSum = sum [w | Column _ (Fixed w) <- cols]
    nExpand = length [() | Column _ Expand <- cols]
    remain = max 0 (avail - fixedSum - gaps)
    each = if nExpand == 0 then 0 else max 8 (remain `div` nExpand)
    width (Column _ (Fixed w)) = w
    width (Column _ Expand) = each

relAge :: UTCTime -> UTCTime -> Text
relAge now t =
  let s = max 0 (floor (diffUTCTime now t)) :: Integer
   in if
        | s < 60 -> T.pack (show s) <> "s"
        | s < 3600 -> T.pack (show (s `div` 60)) <> "m"
        | s < 86400 -> T.pack (show (s `div` 3600)) <> "h"
        | otherwise -> T.pack (show (s `div` 86400)) <> "d"

-- 查詢畫面（logs 等） ---------------------------------------------------------

queryBody :: St -> QueryView -> QueryState -> Widget Name
queryBody st qv qs =
  vBox
    [ inputLine
    , busyLine
    , gridWidget st (qvColumns qv) (qsList qs)
    ]
  where
    inputLine =
      hBox
        [ if qsNlMode qs
            then withAttr attrInfo (txt " AI⟩ ")
            else withAttr attrTitle (txt " ⟩ ")
        , E.renderEditor (txt . T.concat) (qsFocusInput qs) (qsEditor qs)
        ]
    busyLine = case qsBusy qs of
      Just b -> withAttr attrInfo (txt ("   " <> b))
      Nothing -> emptyWidget

-- Detail -------------------------------------------------------------------

detailBody :: St -> DetailState -> Widget Name
detailBody st dt =
  vBox
    [ searchBar dt
    , viewport DetailVP Vertical (vBox lineWidgets)
    ]
  where
    pinned = maybe [] dsPinned (findView st (dtVid dt) >>= rvDetailSchema)
    matchSet = Set.fromList (dtMatches dt)
    curLine = case drop (dtCursor dt) (dtMatches dt) of
      (x : _) -> Just x
      _ -> Nothing
    lineWidgets
      | dtRaw dt = zipWith hl [0 ..] (map rawLineWidget (rawLines (dtContent dt)))
      | otherwise = zipWith hl [0 ..] (map dlineWidget (buildLines pinned (dtContent dt)))
    hl i w
      | Just i == curLine = withDefAttr attrSearchCur w
      | i `Set.member` matchSet = withDefAttr attrSearchHit w
      | otherwise = w

-- | 頁內搜尋列：輸入中顯示編輯器；已送出顯示 query 與命中計數。
searchBar :: DetailState -> Widget Name
searchBar dt = case dtSearchEd dt of
  Just ed -> hBox [withAttr attrInfo (txt " 搜尋 / "), E.renderEditor (txt . T.concat) True ed]
  Nothing
    | T.null (dtQuery dt) -> emptyWidget
    | otherwise ->
        withAttr attrDim . txt $
          " 搜尋:「" <> dtQuery dt <> "」  " <> matchCount <> "   n/N 切換 · Esc 清除"
  where
    matchCount
      | null (dtMatches dt) = "無符合"
      | otherwise = tshow (dtCursor dt + 1) <> "/" <> tshow (length (dtMatches dt))

rawLineWidget :: Text -> Widget Name
rawLineWidget l = txt (if T.null l then " " else l)

dlineWidget :: DLine -> Widget Name
dlineWidget (DLine ind mkey val) =
  hBox [txt (T.replicate (ind * 2) " "), keyW, valW]
  where
    keyW = case mkey of
      Just "-" -> withAttr attrDim (txt "- ")
      Just k -> hBox [withAttr attrJsonKey (txt k), withAttr attrDim (txt ": ")]
      Nothing -> emptyWidget
    valW = case val of
      DSection -> emptyWidget
      DText t -> txt (if T.null t then "\"\"" else t)
      DNum t -> withAttr attrJsonNum (txt t)
      DBool b -> withAttr attrJsonBool (txt (if b then "true" else "false"))
      DNull -> withAttr attrDim (txt "null")
      DEmpty t -> withAttr attrDim (txt t)

-- Overlay ------------------------------------------------------------------

confirmLayer :: Action -> Row -> Widget Name
confirmLayer act row =
  centerLayer . borderWithLabel (withAttr attrTitle (txt " 確認操作 ")) . padAll 1 $
    vBox
      [ txt ("確定要執行「" <> actName act <> "」？")
      , withAttr attrDim (txt ("目標：" <> rowKey row))
      , txt " "
      , txt "[y] 確認    [n / Esc] 取消"
      ]

helpLayer :: St -> Widget Name
helpLayer st =
  centerLayer . borderWithLabel (withAttr attrTitle (txt " 快捷鍵 ")) . padAll 1 $
    vBox $
      map
        keyLine
        [ (":", "command palette（Tab 自動補全 / project <id>）")
        , ("/", "過濾表格 / 或在 Detail 內搜尋 JSON")
        , ("Enter", "進入巢狀子資源（如 datasets → tables），否則開 JSON")
        , ("i", "顯示選取資源的 JSON（info）")
        , ("x", "Detail：樹狀 / 原始 JSON 切換")
        , ("n/N", "Detail：下一個 / 上一個搜尋命中")
        , ("PgUp/PgDn", "Detail：翻頁；g/G 跳到頂 / 底")
        , ("Ctrl-U", "清空目前輸入框")
        , ("Esc", "返回上一層 / 取消輸入 / 清除搜尋")
        , ("r", "手動刷新")
        , ("j/k ↑/↓", "移動選取 / 捲動")
        , ("g/G", "跳到最上 / 最下")
        , ("q", "離開")
        ]
        <> [txt " ", withAttr attrTitle (txt "可用的 view："), viewIndex]
  where
    keyLine (k, d) = hBox [hLimit 12 (padRight Max (withAttr attrInfo (txt k))), txt d]
    viewIndex =
      vBox $
        [ txt ("  " <> vid <> "  （" <> T.intercalate ", " (rvAliases v) <> "）")
        | (vid, v) <- Map.toList (stViews st)
        ]
          <> [ txt ("  " <> qid <> "  （" <> T.intercalate ", " (qvAliases q) <> "）")
             | (qid, q) <- Map.toList (stQueries st)
             ]

-- 上下列 --------------------------------------------------------------------

topBar :: St -> Widget Name
topBar st =
  withAttr attrTitle . padRight Max . hBox $
    [ txt " gcp-tool "
    , withAttr attrDim (txt "│ ")
    , txt (gcProject (stCtx st))
    , withAttr attrDim (txt " │ ")
    , txt title
    , withAttr attrDim (txt age)
    , if gcReadOnly (stCtx st) then withAttr attrErr (txt "  [唯讀]") else emptyWidget
    , withAttr attrDim (txt ("  ⏱" <> clock))
    ]
  where
    clock = T.pack (formatTime defaultTimeLocale "%H:%M:%S" (stNow st))
    (title, age) = case baseScreen st of
      ScrTable vid l _ ->
        ( maybe vid rvTitle (findView st vid)
            <> "（" <> T.pack (show (length (L.listElements l))) <> "）"
        , ageOf vid
        )
      ScrDetail dt ->
        ( maybe (dtVid dt) rvTitle (Map.lookup (dtVid dt) (stViews st))
            <> " › "
            <> shortKey (dtRow dt)
            <> (if dtRaw dt then "  [raw]" else "")
        , ""
        )
      ScrQuery qv qs ->
        ( qvTitle qv
            <> "（" <> T.pack (show (length (L.listElements (qsList qs)))) <> "）"
            <> (if qsNlMode qs then "  [AI 模式]" else "")
        , ""
        )
      _ -> ("", "")
    shortKey = T.takeWhileEnd (/= '/') . rowKey
    ageOf vid = case Map.lookup vid (stData st) >>= vdFetchedAt of
      Just t -> "  fetched " <> relAge (stNow st) t <> " ago"
      Nothing -> ""

promptLine :: St -> Widget Name
promptLine st = case stMode st of
  MNormal -> emptyWidget
  MPalette ed ->
    vBox
      [ hBox [withAttr attrInfo (txt " : "), E.renderEditor (txt . T.concat) True ed]
      , paletteSuggest st (T.concat (E.getEditContents ed))
      ]
  MFilter ed -> hBox [withAttr attrInfo (txt " / "), E.renderEditor (txt . T.concat) True ed]

-- | palette 補全候選提示（Tab 補全）。
paletteSuggest :: St -> Text -> Widget Name
paletteSuggest st inp = case paletteCandidates st inp of
  [] -> emptyWidget
  cands ->
    withAttr attrDim . txt $
      "   " <> T.intercalate "  " (take 8 cands) <> more cands
  where
    more cs = if length cs > 8 then "  … (Tab 補全)" else "   (Tab 補全)"

statusBar :: St -> Widget Name
statusBar st = padRight Max (hBox [msgW, spinner])
  where
    msgW = case (stMsg st, viewStatus) of
      (Just (True, m), _) -> withAttr attrErr (txt (" " <> m))
      (Just (False, m), _) -> withAttr attrInfo (txt (" " <> m))
      (Nothing, Just (VFailed e)) -> withAttr attrErr (txt (" " <> renderError e))
      _ -> withAttr attrDim (txt hints)
    viewStatus = do
      vid <- screenViewId (topScreen st)
      vdStatus <$> Map.lookup vid (stData st)
    spinner
      | Map.null (stInFlight st) = emptyWidget
      | otherwise = withAttr attrInfo (txt "  ⟳ 更新中…")
    hints = case topScreen st of
      ScrTable vid _ _ ->
        let acts = actionHints st vid
            nav = case findView st vid >>= rvDrill of
              Just d -> "  Enter:進入" <> drillLabel d <> "  i:JSON"
              Nothing -> "  i/Enter:JSON"
         in " ?:說明  ::切換  /:過濾  r:刷新" <> nav <> acts <> "  q:離開"
      ScrDetail dt
        | isJust (dtSearchEd dt) -> " 輸入搜尋字串  Enter:執行  Ctrl-U:清空  Esc:取消"
        | otherwise ->
            " Esc:返回  /:搜尋  n/N:命中  j/k:捲動  PgUp/PgDn  g/G:頂/底  x:樹狀/原始"
      ScrConfirm {} -> " y:確認  n/Esc:取消"
      ScrQuery qv qs
        | qsFocusInput qs ->
            " Enter:執行"
              <> (if isJust (qvAssist qv) then "  Ctrl-A:AI 模式" else "")
              <> "  Esc:結果列表  ｜ "
              <> qvPlaceholder qv
        | otherwise -> " e:編輯查詢  Enter:詳細  r:重跑  Esc:返回  q:離開"
      ScrHelp -> " 按 Esc 或 q 關閉"

actionHints :: St -> Text -> Text
actionHints st vid
  | gcReadOnly (stCtx st) = ""
  | otherwise = case findView st vid of
      Nothing -> ""
      Just rv ->
        T.concat ["  " <> T.singleton (actKey a) <> ":" <> actName a | a <- rvActions rv]
