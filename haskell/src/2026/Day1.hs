module Day1 where

import Data.List (sortBy)
import Data.Map qualified as M
import Data.Ord (Down (Down), comparing)
import Data.Text (unpack)
import Data.Text qualified as T

-- $setup
-- >>> let example = "57\n57\n55\n57\n76\n78\n57\n45\n43\n78\n43\n76\n43\n78\n57\n45\n57\n76\n43\n43\n76"

parseInput :: T.Text -> [(Int, Int)]
parseInput t = (\t' -> (read $ unpack t', 1)) <$> T.splitOn "\n" t

mostFrequent :: (Ord a) => (Int -> a) -> T.Text -> [Int]
mostFrequent f t =
  map fst
    $ take 3
    $ sortBy
      (comparing (f . snd))
    $ M.toList
    $ M.fromListWith (+)
    $ parseInput t

part1 :: T.Text -> Int
part1 t = product $ mostFrequent Down t

part2 :: T.Text -> Int
part2 t = product $ mostFrequent id t

-- | Examples
-- >>> part1 example
-- 186276
-- >>> part2 example
-- 193050
