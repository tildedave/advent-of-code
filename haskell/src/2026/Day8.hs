module Day8 where

import Data.List (uncons)
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Debug.Trace (trace, traceShow)
import Text.Megaparsec (many)
import Text.Megaparsec.Char (lowerChar, space, string)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (Parser, parseOrDie)

substring :: Int -> Int -> [a] -> [a]
substring n l = take l . drop (n - 1)

-- we will start naively and assume it does not work for part2
step :: Int -> [a] -> [a]
step n s =
  let next = reverse $ substring n n s
   in s ++ next

-- | step
-- >>> step 1 "abcde"
-- "abcdea"
-- >>> step 2 "abcdea"
-- "abcdeacb"
parseInput :: Parser (String, Int, Int)
parseInput = do
  seed <- string "Seed: " *> many lowerChar <* space
  start <- string "Password start: " *> L.decimal <* space
  l <- string "Password length: " *> L.decimal <* space
  pure $ (seed, start, l)

-- | parseInput
-- >>> parseOrDie parseInput "Seed: abcde\nPassword start: 60\nPassword length: 8"
-- ("abcde",60,8)

-- answer seed start len =
--   substring start len $
--     snd $
--       fst $
--         fromJust $
--           uncons $
--             dropWhile (\(_, s) -> length s < (start + len)) $
--               iterate (\(n, s) -> (n + 1, step n s)) (0, seed)

-- | part1
-- >>> part1 "Seed: abcde\nPassword start: 60\nPassword length: 8"
-- "dceacbed"

-- OK as expected, part2 is the scale up
-- 100000000000060 means we need a closed form solution
-- length increases 1, 2, 3, 4, 5, 6 - triangular number n(n - 1) / 2 + startlength
-- 100000000000060 + 8 --> ~ 14 millionth step, 14142136
-- feels most productive to work backwards by character
-- does this really mean we're going to be doing 14 million iterations downwards?
-- seems easiest to pre-pad the string and when we get to negatives we're good.

triangularNumbers :: [(Integer, Integer)]
triangularNumbers = [(n, n * (n + 1) `div` 2) | n <- [0 ..]]

-- a = n * (n + 1) / 2 --> 2a = n * n + n

isqrt :: Int -> Int
isqrt n = [x | x <- [0 ..], x * x >= n] !! 0

-- from Google
nextTriangularIndex :: Int -> Int
nextTriangularIndex x = floor $ ((((1 :: Double) + sqrt (fromIntegral (8 * x + 1))) / 2))

-- next issue: we need to sometimes reverse the step down based on the parity
-- of the index. that's where the need to see the triangular number above, so
-- that we can reduce it from the start.  OK
-- feels like I can do this but also I will never understand it coming back
-- to it :-)

descend :: Int -> Int -> Int
descend initialLength n =
  let tindx = nextTriangularIndex n -- n was added during step idx
      idx = if ((tindx * (tindx + 1)) `div` 2 == n) then (tindx - 1) else tindx
      -- startOfSegment = ((idx - 1) * idx) `div` 2
      endOfSegment = ((idx + 1) * idx) `div` 2 -- (not inclusive)
      nextStart = idx - initialLength - 1
   in -- nextEnd = idx - initialLength + idx -- (not inclusive)
      nextStart + (endOfSegment - 1 - n)

-- Step 5:
-- abcdeacbedccaed
--   ^^^^^ vvvvv
-- abcdeacbedccaedebcae
-- -1 --> 14
-- 3 --> 10

-- | descend
-- >>> descend 5 14
-- -1
-- >>> descend 5 10
-- 3
-- >>> descend 5 10
-- 3
-- >>> descend 5 20
-- 0
-- >>> descend 5 19
-- 1
-- >>> descend 5 0
-- -5
charAtIdx :: String -> Int -> Char
charAtIdx s n =
  let helper i =
        if
          | i < 0 -> s !! (i + l)
          | otherwise -> helper (descend l i)
   in helper (n - l)
  where
    l = length s

password :: String -> Int -> Int -> String
password s n l =
  map (charAtIdx s) [n .. n + l - 1]

-- | charAtIdx
-- >>> password "abcde" 0 5
-- "abcde"
-- >>> password "abcde" 1 5
-- "bcdea"
-- >>> password "abcde" 0 20
-- "abcdeacbedccaedebcae"
-- >>> charAtIdx "abcde" 19
-- 'e'
-- >>> charAtIdx "abcde" 19
-- 'e'
-- >>> charAtIdx "abcde" 25
-- 'a'
-- >>> charAtIdx "abcde" 26
-- 'a'
-- >>> charAtIdx "abcde" 37
-- 'c'
-- >>> charAtIdx "abcde" 38
-- 'd'
-- >>> password "abcde" 25 10
-- "aaccdebcde"

-- >>> password "abcde" 60 8
-- WAS "dceacbed"
-- NOW "ceacbedea"

-- >>> charAtIdx "abcde" 60
-- 'd'
-- >>> password "abcde" 100000000000060 8
-- "edebcaac"

part1 :: T.Text -> String
part1 t =
  let (seed, start, len) = parseOrDie parseInput t
   in password seed (start - 1) len

part2 :: T.Text -> String
part2 t =
  let (seed, start, len) = parseOrDie parseInput t
   in password seed (start - 1 + 100000000000000) len
