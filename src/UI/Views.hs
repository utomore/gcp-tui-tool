-- | 畫面繪製（純函式）。
module UI.Views
  ( drawUI
  ) where

import Brick hiding (Fixed)
import Brick.Widgets.Border (borderWithLabel)
import Brick.Widgets.Center (centerLayer)
import Brick.Widgets.Edit qualified as E
import Brick.Widgets.List qualified as L
import Data.Aeson qualified as A
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.List (intersperse)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.Time (UTCTime, defaultTimeLocale, diffUTCTime, formatTime)

import Core.Detail (DLine (..), DVal (..), buildLines)
import Core.Error (renderError)
import Core.Fmt (sparkline)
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
  ScrTable vid l _ -> gridWidget st (maybe [] rvColumns (Map.lookup vid (stViews st))) l
  ScrDetail vid _ content rawMode -> detailBody st vid content rawMode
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

detailBody :: St -> Text -> A.Value -> Bool -> Widget Name
detailBody st vid content rawMode
  | rawMode = rawJsonBody content
  | otherwise =
      viewport DetailVP Vertical . vBox . map dlineWidget $
        buildLines pinned content
  where
    pinned = maybe [] dsPinned (Map.lookup vid (stViews st) >>= rvDetailSchema)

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

rawJsonBody :: A.Value -> Widget Name
rawJsonBody content =
  viewport DetailVP Vertical . vBox . map txt' . TL.lines $
    TLE.decodeUtf8 (encodePretty content)
  where
    txt' l = txt (if TL.null l then " " else TL.toStrict l)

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
        [ (":", "command palette（view 別名 / project <id>）")
        , ("/", "過濾目前表格")
        , ("Enter", "檢視選取資源的詳細內容")
        , ("x", "Detail：樹狀 / 原始 JSON 切換")
        , ("Esc", "返回上一層 / 取消輸入")
        , ("r", "手動刷新")
        , ("j/k ↑/↓", "移動選取")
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
        ( maybe vid rvTitle (Map.lookup vid (stViews st))
            <> "（" <> T.pack (show (length (L.listElements l))) <> "）"
        , ageOf vid
        )
      ScrDetail vid row _ rawMode ->
        ( maybe vid rvTitle (Map.lookup vid (stViews st))
            <> " › "
            <> shortKey row
            <> (if rawMode then "  [raw]" else "")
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
  MPalette ed -> hBox [withAttr attrInfo (txt " : "), E.renderEditor (txt . T.concat) True ed]
  MFilter ed -> hBox [withAttr attrInfo (txt " / "), E.renderEditor (txt . T.concat) True ed]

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
         in " ?:說明  ::切換  /:過濾  r:刷新  q:離開" <> acts
      ScrDetail {} -> " Esc:返回  j/k:捲動  x:樹狀/原始 JSON 切換"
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
  | otherwise = case Map.lookup vid (stViews st) of
      Nothing -> ""
      Just rv ->
        T.concat ["  " <> T.singleton (actKey a) <> ":" <> actName a | a <- rvActions rv]
