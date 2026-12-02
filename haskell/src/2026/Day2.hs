module Day2 where

import Data.Foldable (maximumBy)
import Data.Function (on)
import Data.Map qualified as M
import Data.Maybe (mapMaybe)
import Data.Text qualified as T

nextIdx :: String -> Int -> Char -> Int
nextIdx s idx ch =
  [idx + x | x <- [1 ..], s !! (idx + x) == ch] !! 0

totalDistance :: String -> Int
totalDistance program = foldl' (nextIdx (cycle "roygbv")) 0 program

totalDistanceLongest :: String -> Int
totalDistanceLongest program =
  let helper curr remainingProgram =
        if M.size remainingProgram == 0
          then
            curr
          else
            let (ch', idx) =
                  maximumBy (compare `on` snd) $
                    ( mapMaybe
                        (\ch -> (ch, nextIdx s curr ch) <$ M.lookup ch remainingProgram)
                        ['r', 'o', 'y', 'g', 'b', 'v']
                    )
             in helper
                  idx
                  ( M.update
                      (\n -> if n == 1 then Nothing else Just $ n - 1)
                      ch'
                      remainingProgram
                  )
   in helper 0 (M.fromListWith (+) (map (\ch -> (ch, 1 :: Int)) program))
  where
    s = (cycle "roygbv")

part1 :: T.Text -> Int
part1 = totalDistance . T.unpack

-- | part1
-- >>> part1 "obbvb"
-- 16
-- >>> part1 "roygbv"
-- 11
-- >>> part1 "vbgyor"
-- 30
-- >>> part1 "vvvvvv"
-- 35
part2 :: T.Text -> Int
part2 = totalDistanceLongest . T.unpack

-- | part2
-- >>> part2 "rybryb"
-- 32
-- >>> part2 "vrvbvg"
-- 33
-- >>> part2 "groovyyoyo"
-- 55
-- >>> part2 "roygbvroygbvroygbv"
-- 103
