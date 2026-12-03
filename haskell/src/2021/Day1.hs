module Day1 where

import Data.List (uncons)
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Util (int)

parseInput :: T.Text -> [Int]
parseInput t = (int . T.unpack) <$> T.splitOn "\n" t

part1 :: T.Text -> Int
part1 t =
  let (h, tl) = fromJust $ uncons (parseInput t)
   in snd $ foldl' (\(prev, total) n -> (n, if n > prev then total + 1 else total)) (h, 0) tl

-- | part1
-- >>> part1 "199\n200\n208\n210\n200\n207\n240\n269\n260\n263"
-- 7
sum3 :: (Num a) => (a, a, a) -> a
sum3 (x, y, z) = x + y + z

part2 :: T.Text -> Int
part2 t =
  let l = parseInput t
      s = zip3 l (drop 1 l) (drop 2 l)
   in length $ filter (\(a, b) -> sum3 a < sum3 b) $ zip s (drop 1 s)

-- | part2
-- >>> part2 "199\n200\n208\n210\n200\n207\n240\n269\n260\n263"
-- 5
