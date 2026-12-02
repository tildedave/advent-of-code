module Day2 where

import Data.Text qualified as T
import Debug.Trace (trace, traceShow)

nextIdx :: String -> Int -> Char -> Int
nextIdx s idx ch =
  if s !! idx == ch
    then
      idx
    else
      nextIdx s (idx + 1) ch

-- | nextIdx
-- nextIdx cycle "roygbv"
totalDistance :: String -> Int
totalDistance program =
  fst $
    foldl'
      ( \(curr, steps) ch ->
          let n = nextIdx s (curr + 1) ch
           in (n, n : steps)
      )
      (0, [])
      program
  where
    s = (cycle "roygbv")

-- | totalDistance
-- >>> totalDistance "obbvb"
-- 16
-- >>> totalDistance "roygbv"
-- 11
-- >>> totalDistance "vbgyor"
-- 30
-- >>> totalDistance "vvvvvv"
-- 35
part1 :: T.Text -> Int
part1 = totalDistance . T.unpack

part2 :: T.Text -> Int
part2 _ = 1
