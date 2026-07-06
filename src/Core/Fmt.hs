-- | 純格式化工具：sparkline、數值、下採樣。可被模組與 UI 共用、可單元測試。
module Core.Fmt
  ( sparkline
  , fmtNum
  , downsample
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Text.Printf (printf)

-- | 把一串數值畫成 Unicode block sparkline（min→▁、max→█，全平→中段）。
sparkline :: [Double] -> Text
sparkline raw = case filter (not . isNaN) raw of
  [] -> ""
  xs ->
    let lo = minimum xs
        hi = maximum xs
        rng = hi - lo
        levels = "▁▂▃▄▅▆▇█" :: Text
        nl = T.length levels
        pick x
          | rng <= 0 = T.index levels (nl `div` 2)
          | otherwise =
              let i = floor ((x - lo) / rng * fromIntegral (nl - 1))
               in T.index levels (max 0 (min (nl - 1) i))
     in T.pack (map pick xs)

-- | 精簡數值格式：4 位有效數字、去尾零（0.30→"0.3"、5.0→"5"）；
-- 一千萬以下的整數值直接顯示整數（12345→"12345"，不變科學記號）。
fmtNum :: Double -> Text
fmtNum x
  | isNaN x = "-"
  | isInfinite x = if x > 0 then "∞" else "-∞"
  | x == fromIntegral r && abs x < 1e7 = T.pack (show r)
  | otherwise = stripZeros (T.pack (printf "%.4g" x))
  where
    r = round x :: Integer
    -- printf 的 %g 會補尾零；自行去除（保留科學記號的指數部分）。
    stripZeros t =
      let (mant, expo) = T.breakOn "e" t
          mant'
            | T.isInfixOf "." mant = T.dropWhileEnd (== '.') (T.dropWhileEnd (== '0') mant)
            | otherwise = mant
       in mant' <> expo

-- | 等距下採樣到至多 n 個元素，保留原順序（sparkline 太寬時用）。
downsample :: Int -> [a] -> [a]
downsample n xs
  | n <= 0 = []
  | len <= n = xs
  | otherwise = [xs !! (i * len `div` n) | i <- [0 .. n - 1]]
  where
    len = length xs
