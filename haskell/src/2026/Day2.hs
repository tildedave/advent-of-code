module Day2 where

import Data.Foldable (maximumBy)
import Data.Function (on)
import Data.Map qualified as M
import Data.Maybe (mapMaybe)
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

-- | nextIdx
-- nextIdx cycle "roygbv"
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
                        ( \ch -> do
                            _ <- M.lookup ch remainingProgram
                            pure $ (ch, nextIdx s (curr + 1) ch)
                        )
                        ['r', 'o', 'y', 'g', 'b', 'v']
                    )
             in helper
                  idx
                  ( M.update
                      ( \n ->
                          if n - 1 == 0 then Nothing else Just $ n - 1
                      )
                      ch'
                      remainingProgram
                  )
   in helper 0 (M.fromListWith (+) (map (\ch -> (ch, 1 :: Int)) program))
  where
    --   fst $
    --     M.foldr
    --       ( \(curr, steps) ch ->

    --            in (n, n : steps)
    --       )
    --       (0, [], (M.fromList (map (\ch -> (ch, 1)) program)))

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
