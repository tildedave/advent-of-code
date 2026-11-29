module Day20 where

import Control.Exception (assert)
import Data.List (findIndex, uncons)
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Text.Megaparsec.Char.Lexer qualified as L
import Util (modPositive, parseOrDie)

parseFile :: T.Text -> [Int]
parseFile t = map (parseOrDie (L.signed (pure ()) L.decimal)) (T.splitOn "\n" t)

rearrange :: (Eq a) => a -> [a] -> [a]
rearrange a l =
  let idx = fromJust $ findIndex (== a) l
      (hd, tl) = splitAt idx l
      (x, xs) = fromJust $ uncons tl
   in ((assert (x == a) x) : (xs ++ hd))

--
-- 1 moves between 2 and -3:
-- 2, 1, -3, 3, -2, 0, 4
-- original index: 0 (always)
-- new index: n

-- | rearrange
-- >>> rearrange (-3 :: Int) [1,2,-3,3,-2,0,4]
-- [-3,3,-2,0,4,1,2]
mix :: (Int, Int) -> [(Int, Int)] -> [(Int, Int)]
mix (idx, a) l =
  let newIdx = modPositive a ((length l) - 1)
      (pref, suff) = splitAt (newIdx + 1) l'
   in drop 1 pref ++ [(idx, a)] ++ suff
  where
    l' = rearrange (idx, a) l

-- | mix

-- I broke these when I moved to tuples
-- >>> mix (1) (zip [0..] [1,2,-3,3,-2,0,4]
-- [2,1,-3,3,-2,0,4]
-- >>> mix (2) [2, 1, -3, 3, -2, 0, 4]
-- [1,-3,2,3,-2,0,4]
-- >>> mix (-3) [1,-3,2,3,-2,0,4]
-- [2,3,-2,-3,0,4,1]
-- >>> mix (3) [2,3,-2,-3,0,4,1]
-- [-2,-3,0,3,4,1,2]

--   let idx = fromJust $ findIndex (== a) l
--       (hd, tl) = splitAt idx l
--       (x, xs) = fromJust $ uncons tl
--       newIdx = modPositive a (length l)
--    in ((assert (x == a) x) : (xs ++ hd))

-- | parseFile
-- >>> parseFile "1\n2\n-3\n3\n-2\n0\n4"
-- [1,2,-3,3,-2,0,4]
part1 :: T.Text -> Int
part1 t =
  let encrypted = foldl' (flip mix) file file
      zeroIdx = fromJust $ findIndex (\x -> snd x == 0) encrypted
   in sum
        [ (snd $ encrypted !! (modPositive (zeroIdx + 1000) l)),
          (snd $ encrypted !! (modPositive (zeroIdx + 2000) l)),
          (snd $ encrypted !! (modPositive (zeroIdx + 3000) l))
        ]
  where
    file = zip [0 ..] (parseFile t)
    l = length file

-- | part1
-- >>> part1 "1\n2\n-3\n3\n-2\n0\n4"
-- 3
part2 :: T.Text -> Int
part2 t =
  let encrypted = iterate (\f -> foldl' (flip mix) f file) file !! 10
      zeroIdx = fromJust $ findIndex (\x -> snd x == 0) encrypted
   in sum
        [ (snd $ encrypted !! (modPositive (zeroIdx + 1000) l)),
          (snd $ encrypted !! (modPositive (zeroIdx + 2000) l)),
          (snd $ encrypted !! (modPositive (zeroIdx + 3000) l))
        ]
  where
    file = zip [0 ..] $ (* 811589153) <$> parseFile t
    l = length file

-- | part2
-- >>> part2 "1\n2\n-3\n3\n-2\n0\n4"
-- 1623178306
