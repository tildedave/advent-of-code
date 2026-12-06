module Day3 where

import Data.Char (digitToInt)
import Data.List (uncons)
import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Util (leastFrequent, mostFrequent)

-- frequencies :: [[Int]] -> [(Int, Int)]
frequencies :: (Ord k, Num a) => [k] -> [(k, a)]
frequencies l = M.toList $ M.fromListWith (+) $ (\x -> (x, 1)) <$> l

binaryToDecimal :: (Num b) => [b] -> b
binaryToDecimal binary =
  foldl' (\acc (n, d) -> acc + d * 2 ^ n) 0 $ zip [l - 1, l - 2 .. 0] binary
  where
    l = length binary

parseDigitList :: T.Text -> [[Int]]
parseDigitList t = ((map digitToInt) . T.unpack) <$> T.splitOn "\n" t

part1 :: T.Text -> Int
part1 t =
  let l = parseDigitList t
      width = length $ fst $ fromJust $ uncons l
      f = [[line !! x | line <- l] | x <- [0 .. width - 1]]
      gamma = mostFrequent <$> f
      epsilon = leastFrequent <$> f
   in (binaryToDecimal gamma) * (binaryToDecimal epsilon)

-- | part1
-- >>> part1 "00100\n11110\n10110\n10111\n10101\n01111\n00111\n11100\n10000\n11001\n00010\n01010"
-- 198
part2 :: T.Text -> Int
part2 t =
  let l = parseDigitList t
      width = length $ fst $ fromJust $ uncons l
   in ( binaryToDecimal $
          reverse $
            fst $
              foldl'
                ( \(result, l') x ->
                    let winningBit = mostFrequent ([line !! x | line <- l'])
                     in ((winningBit : result), filter (\line -> line !! x == winningBit) l')
                )
                ([], l)
                [0 .. width - 1]
      )
        * ( binaryToDecimal $
              reverse $
                fst $
                  foldl'
                    ( \(result, l') x ->
                        let winningBit = leastFrequent ([line !! x | line <- l'])
                         in ((winningBit : result), filter (\line -> line !! x == winningBit) l')
                    )
                    ([], l)
                    [0 .. width - 1]
          )

-- | part2
-- >>> part2 "00100\n11110\n10110\n10111\n10101\n01111\n00111\n11100\n10000\n11001\n00010\n01010"
-- 230
