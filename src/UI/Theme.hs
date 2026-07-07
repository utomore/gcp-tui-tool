module UI.Theme
  ( theMap
  , statusAttr
  , attrHeader
  , attrTitle
  , attrErr
  , attrInfo
  , attrDim
  , attrJsonKey
  , attrJsonNum
  , attrJsonBool
  , attrSearchHit
  , attrSearchCur
  ) where

import Brick (AttrMap, AttrName, attrMap, attrName, bg, fg, on)
import Brick.Widgets.Edit qualified as E
import Brick.Widgets.List qualified as L
import Graphics.Vty.Attributes

import Core.Types (StatusKind (..))

attrHeader, attrTitle, attrErr, attrInfo, attrDim :: AttrName
attrHeader = attrName "header"
attrTitle = attrName "title"
attrErr = attrName "err"
attrInfo = attrName "info"
attrDim = attrName "dim"

attrJsonKey, attrJsonNum, attrJsonBool :: AttrName
attrJsonKey = attrName "json-key"
attrJsonNum = attrName "json-num"
attrJsonBool = attrName "json-bool"

-- | 搜尋高亮：hit = 一般命中（只設背景，前景仍由內層 JSON 顏色決定）；
-- cur = 目前命中（強背景）。以 withDefAttr 套用，讓內層前景色仍生效。
attrSearchHit, attrSearchCur :: AttrName
attrSearchHit = attrName "search-hit"
attrSearchCur = attrName "search-cur"

statusAttr :: StatusKind -> AttrName
statusAttr = \case
  StOk -> attrName "status-ok"
  StWarn -> attrName "status-warn"
  StErr -> attrName "status-err"
  StPending -> attrName "status-pending"

theMap :: AttrMap
theMap =
  attrMap
    defAttr
    [ (L.listSelectedAttr, black `on` cyan)
    , (attrHeader, withStyle (fg white) bold)
    , (attrTitle, withStyle (fg cyan) bold)
    , (attrErr, fg red)
    , (attrInfo, fg green)
    , (attrDim, fg brightBlack)
    , (statusAttr StOk, fg green)
    , (statusAttr StWarn, fg yellow)
    , (statusAttr StErr, fg red)
    , (statusAttr StPending, fg cyan)
    , (attrJsonKey, fg cyan)
    , (attrJsonNum, fg yellow)
    , (attrJsonBool, fg magenta)
    , (attrSearchHit, bg (rgbColor (60 :: Int) 60 0))
    , (attrSearchCur, black `on` yellow)
    , (E.editAttr, defAttr)
    , (E.editFocusedAttr, defAttr)
    ]
