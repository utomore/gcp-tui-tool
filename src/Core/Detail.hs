-- | Detail 畫面的 JSON → 樹狀行 轉換（純函式，可測試）。
-- 呈現（顏色、縮排字元）由 UI 層決定；這裡只產生結構化的行。
module Core.Detail
  ( DLine (..)
  , DVal (..)
  , buildLines
  , dlineText
  , rawLines
  , displayLines
  , matchLines
  ) where

import Data.Aeson (Value (..))
import Data.Aeson.Encode.Pretty (encodePretty)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KM
import Data.Scientific (FPFormat (Fixed), formatScientific, isInteger, toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import Data.Vector qualified as V

import Core.Fmt (fmtNum)

-- | 一行：縮排層級、鍵（陣列元素為 "-"、頂層純量為 Nothing）、值。
data DLine = DLine
  { dIndent :: Int
  , dKey :: Maybe Text
  , dVal :: DVal
  }
  deriving (Eq, Show)

data DVal
  = DText Text -- ^ 字串（已截斷、換行已摺疊）
  | DNum Text
  | DBool Bool
  | DNull
  | DEmpty Text -- ^ "{}" 或 "[]"
  | DSection -- ^ 物件/陣列的標題行（值在下層）
  deriving (Eq, Show)

-- | 把 JSON 展開成樹狀行。pinned：頂層要置頂的鍵（依序）。
buildLines :: [Text] -> Value -> [DLine]
buildLines pinned = \case
  Object o -> concatMap (uncurry (entry 0)) (orderTop (KM.toList o))
  v -> go 0 v
  where
    orderTop pairs =
      let name k = Key.toText k
          pick p = [kv | kv@(k, _) <- pairs, name k == p]
          rest = [kv | kv@(k, _) <- pairs, name k `notElem` pinned]
       in concatMap pick pinned <> rest

go :: Int -> Value -> [DLine]
go ind = \case
  Object o -> concatMap (uncurry (entry ind)) (KM.toList o)
  Array a -> concatMap item (V.toList a)
  v -> [DLine ind Nothing (scalar v)]
  where
    item v = case v of
      Object _ -> DLine ind (Just "-") DSection : go (ind + 1) v
      Array _ -> DLine ind (Just "-") DSection : go (ind + 1) v
      _ -> [DLine ind (Just "-") (scalar v)]

entry :: Int -> KM.Key -> Value -> [DLine]
entry ind k v = case v of
  Object o
    | KM.null o -> [DLine ind key (DEmpty "{}")]
    | otherwise -> DLine ind key DSection : go (ind + 1) v
  Array a
    | V.null a -> [DLine ind key (DEmpty "[]")]
    | otherwise -> DLine ind key DSection : go (ind + 1) v
  _ -> [DLine ind key (scalar v)]
  where
    key = Just (Key.toText k)

scalar :: Value -> DVal
scalar = \case
  String s -> DText (clip s)
  Number n
    | isInteger n -> DNum (T.pack (formatScientific Fixed (Just 0) n))
    | otherwise -> DNum (fmtNum (toRealFloat n))
  Bool b -> DBool b
  Null -> DNull
  v -> DText (clip (T.pack (show v))) -- 不會發生（複合值走 entry/go）

-- | 長字串截斷（token、憑證…）並摺疊換行成單行。
clip :: Text -> Text
clip s0 =
  let s = T.intercalate "␤" (T.lines s0)
   in if T.length s > 120
        then T.take 119 s <> "…"
        else s

-- 搜尋 / 行文字 ---------------------------------------------------------------

-- | 樹狀行的純文字（供搜尋比對；須與 UI.dlineWidget 的可見文字一致）。
dlineText :: DLine -> Text
dlineText (DLine ind mkey val) =
  T.replicate (ind * 2) " " <> keyPart <> valPart
  where
    keyPart = case mkey of
      Just "-" -> "- "
      Just k -> k <> ": "
      Nothing -> ""
    valPart = case val of
      DSection -> ""
      DText t -> if T.null t then "\"\"" else t
      DNum t -> t
      DBool b -> if b then "true" else "false"
      DNull -> "null"
      DEmpty t -> t

-- | 原始 JSON（aeson-pretty）逐行文字。
rawLines :: Value -> [Text]
rawLines = map TL.toStrict . TL.lines . TLE.decodeUtf8 . encodePretty

-- | 目前模式（raw / 樹狀）下的顯示行文字；索引與 UI 渲染一致。
displayLines :: Bool -> [Text] -> Value -> [Text]
displayLines raw pinned content
  | raw = rawLines content
  | otherwise = map dlineText (buildLines pinned content)

-- | 不分大小寫的子字串比對，回傳命中的行索引（0 起算）。
matchLines :: Text -> [Text] -> [Int]
matchLines q ls
  | T.null needle = []
  | otherwise = [i | (i, l) <- zip [0 ..] ls, needle `T.isInfixOf` T.toLower l]
  where
    needle = T.toLower (T.strip q)
