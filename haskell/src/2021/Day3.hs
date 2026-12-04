module Day3 where

import Data.Char (digitToInt)
import Data.List (uncons)
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Util (leastFrequent, mostFrequent)

binaryToDecimal :: (Num b) => [b] -> b
binaryToDecimal binary =
  foldl' (\acc (n, d) -> acc + d * 2 ^ n) 0 $ zip [l - 1, l - 2 .. 0] binary
  where
    l = length binary

part1 :: T.Text -> Int
part1 t =
  let l = ((map digitToInt) . T.unpack) <$> T.splitOn "\n" t
      width = length $ fst $ fromJust $ uncons l
      frequencies = [[line !! x | line <- l] | x <- [0 .. width - 1]]
      gamma = mostFrequent <$> frequencies
      epsilon = leastFrequent <$> frequencies
   in (binaryToDecimal gamma) * (binaryToDecimal epsilon)

-- | part1
-- >>> part1 "00100\n11110\n10110\n10111\n10101\n01111\n00111\n11100\n10000\n11001\n00010\n01010"
-- 198
part2 :: T.Text -> Int
part2 _ = 1
