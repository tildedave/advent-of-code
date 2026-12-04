module Day4 where

import Data.List (uncons)
import Data.List.Split (chunksOf)
import Data.Maybe (fromJust)
import Data.Text qualified as T

-- feels like we can just try each number

isCompatible :: String -> String -> Bool
isCompatible ('?' : s1) (_ : s2) = isCompatible s1 s2
isCompatible (_ : s1) ('?' : s2) = isCompatible s1 s2
isCompatible _ [] = True
isCompatible [] _ = True
isCompatible (x : s1) (y : s2) = if x == y then isCompatible s1 s2 else False

-- | isCompatible
-- >>> isCompatible "?" "v"
-- True
-- >>> isCompatible "rgb" "r"
-- True
-- >>> isCompatible "o??" "v??"
-- False
canPrintBarcode :: String -> Int -> Bool
canPrintBarcode s n =
  all id [isCompatible l1 l2 | let chunks = (chunksOf n s), l1 <- chunks, l2 <- chunks]

minLabels :: String -> Int
minLabels s = fst $ fromJust $ uncons $ dropWhile (not . canPrintBarcode s) [1 ..]

part1 :: T.Text -> Int
part1 t = sum $ (minLabels . T.unpack) <$> T.splitOn "\n" t

part2 :: T.Text -> Int
part2 = minLabels . T.unpack . T.replace "\n" ""

-- | part1 and part2
-- >>> part1 "rgbrgbrgbr\n?rv\no??v???y\n??bg?v??\n??b?????\n???"
-- 16
-- >>> part2 "rro??\n?g\n?g???\n??r?????\n??g?\n??\nyy?v?o\n???v\nb?g??\n?y??v?or\n????r?o\n??\n?????\n?r??v?r\n"
-- 16
