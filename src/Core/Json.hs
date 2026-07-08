-- | aeson Value 的路徑存取小工具（模組解析 API 回應用）。
module Core.Json
  ( jVal
  , jText
  , jNum
  , jBool
  , jArray
  , jObject
  , jIx
  , lastSeg
  , aggregated
  , parseTime
  , commonPrefix
  , tshow
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (Value (..))
import Data.Aeson.Key (Key)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap (KeyMap)
import Data.Aeson.KeyMap qualified as KM
import Data.Maybe (fromMaybe)
import Data.Scientific (toRealFloat)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, zonedTimeToUTC)
import Data.Time.Format.ISO8601 (iso8601ParseM)
import Data.Vector qualified as V
import Text.Read (readMaybe)

-- | 依 key 路徑往下取值。
jVal :: [Key] -> Value -> Maybe Value
jVal [] v = Just v
jVal (k : ks) (Object o) = KM.lookup k o >>= jVal ks
jVal _ _ = Nothing

jText :: [Key] -> Value -> Maybe Text
jText ks v = case jVal ks v of
  Just (String t) -> Just t
  _ -> Nothing

-- | 取數值；也接受字串形式的數字（GCP 的 int64 常以字串回傳）。
jNum :: [Key] -> Value -> Maybe Double
jNum ks v = case jVal ks v of
  Just (Number n) -> Just (toRealFloat n)
  Just (String s) -> readMaybe (T.unpack s)
  _ -> Nothing

jBool :: [Key] -> Value -> Maybe Bool
jBool ks v = case jVal ks v of
  Just (Bool b) -> Just b
  _ -> Nothing

jArray :: [Key] -> Value -> Maybe [Value]
jArray ks v = case jVal ks v of
  Just (Array a) -> Just (V.toList a)
  _ -> Nothing

jObject :: [Key] -> Value -> Maybe (KeyMap Value)
jObject ks v = case jVal ks v of
  Just (Object o) -> Just o
  _ -> Nothing

-- | 取陣列第 i 個元素。
jIx :: Int -> Value -> Maybe Value
jIx i (Array a) = a V.!? i
jIx _ _ = Nothing

-- | URL 最後一段："…/zones/us-central1-a" → "us-central1-a"。
lastSeg :: Text -> Text
lastSeg = T.takeWhileEnd (/= '/')

-- | 展平 compute aggregatedList 回應。items 為「scope → { key: [...] }」，
-- 回傳 (scope, 元素) 配對；scope 為 items 的鍵（如 "regions/us-central1"、"global"），
-- 供 global 資源（自身無 region 欄位）從 scope 推導範圍。
aggregated :: Key -> Value -> [(Text, Value)]
aggregated k v = case jObject ["items"] v of
  Nothing -> []
  Just km -> concatMap scopeItems (KM.toList km)
  where
    scopeItems (sk, sv) =
      [(Key.toText sk, item) | item <- fromMaybe [] (jArray [k] sv)]

-- | RFC3339 時間（"…Z" 或帶時區偏移皆可）。
parseTime :: Text -> Maybe UTCTime
parseTime t = iso8601ParseM s <|> (zonedTimeToUTC <$> iso8601ParseM s)
  where
    s = T.unpack t

tshow :: (Show a) => a -> Text
tshow = T.pack . show

-- | 一組字串的最長共同前綴（自動補全用）。
commonPrefix :: [Text] -> Text
commonPrefix [] = ""
commonPrefix (x : xs) = foldr take2 x xs
  where
    take2 a b = T.pack (map fst (takeWhile (uncurry (==)) (T.zip a b)))
