module Day11 where

import Data.List (sort, uncons)
import Data.Maybe (catMaybes)
import Data.Text qualified as T
import Debug.Trace (trace, traceShow)
import Text.Megaparsec (choice, optional)
import Text.Megaparsec.Char (string)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, parseOrDie)

data Modifier = LessThan Int | GreaterThan Int deriving (Show)

data Instruction = Add Int (Maybe Modifier) | Minus Int (Maybe Modifier) deriving (Show)

-- $setup
-- >>> example = "acc = acc + 48 if acc < 460\nacc = 1538 - acc\nacc = 2109 - acc if acc > 1055\nacc = acc + 513\nacc = acc + -8 if acc > 1554\nacc = 3937 - acc\nacc = 4773 - acc if acc > 2385\nacc = acc + 1 if acc > 2380\nacc = 4765 - acc if acc < 2382\nacc = acc + -1 if acc < 2384\nacc = 4769 - acc if acc < 2385\nacc = acc + -359"

modifier :: Parser (Modifier)
modifier = string " if acc " *> choice [LessThan <$ string "< ", GreaterThan <$ string "> "] <*> L.signed (pure ()) L.decimal

instruction :: Parser Instruction
instruction =
  string "acc = "
    *> choice
      [ Add <$ string "acc + " <*> L.signed (pure ()) L.decimal,
        Minus <$> L.signed (pure ()) L.decimal <* string " - acc"
      ]
    <*> optional modifier

step :: Int -> Instruction -> Int
step a (Add m (Nothing)) = a + m
step a (Add m (Just (LessThan n))) = if a < n then a + m else a
step a (Add m (Just (GreaterThan n))) = if a > n then a + m else a
step a (Minus m (Nothing)) = m - a
step a (Minus m (Just (LessThan n))) = if a < n then m - a else a
step a (Minus m (Just (GreaterThan n))) = if a > n then m - a else a

-- | parsing
-- >>> (parseOrDie instruction) <$> T.splitOn "\n" example
-- [Add 48 (Just (LessThan 460)),Minus 1538 Nothing,Minus 2109 (Just (GreaterThan 1055)),Add 513 Nothing,Add (-8) (Just (GreaterThan 1554)),Minus 3937 Nothing,Minus 4773 (Just (GreaterThan 2385)),Add 1 (Just (GreaterThan 2380)),Minus 4765 (Just (LessThan 2382)),Add (-1) (Just (LessThan 2384)),Minus 4769 (Just (LessThan 2385)),Add (-359) Nothing]
-- >>> part1 example
-- 3545
part1 :: T.Text -> Int
part1 t = foldl' step 2026 $ (parseOrDie instruction) <$> T.splitOn "\n" t

-- as somewhat expected from looking at the input we need to run this in reverse for part 2
-- we will also use intervals (of course).
-- copied from Day 15 2022

type Interval = (Int, Int)

inInterval :: (Ord a) => a -> (a, a) -> Bool
inInterval a (lo, hi) = lo <= a && a <= hi

overlaps :: Interval -> Interval -> Bool
overlaps (lo, hi) (lo2, hi2) =
  not ((hi < lo2) || (lo > hi2))

mkInterval :: (Ord b) => b -> b -> (b, b)
mkInterval a b = (min a b, max a b)

canMerge :: Interval -> Interval -> Bool
canMerge i1@(lo, hi) i2@(lo2, hi2) = hi + 1 == lo2 || lo == hi2 + 1 || overlaps i1 i2

merge :: Interval -> Interval -> Interval
merge i1@(lo, hi) i2@(lo2, hi2) =
  if
    | canMerge i1 i2 -> (min lo lo2, max hi hi2)
    | otherwise -> error "intervals must overlap"

-- | overlaps
-- >> overlaps (1, 3) (4, 6)
-- (1, 6)
-- >> overlaps (4, 6) (1, 3)
-- (1, 6)

-- | merge
-- >>> merge (421,422) (423,424)
-- (421,424)
-- >>> mergeIntervals [(421,422),(423,424)]
-- [(421,424)]

-- mergeIntervalIn :: [Interval] -> (Interval) -> [Interval]
-- mergeIntervalIn [] i = [i]
-- mergeIntervalIn (x : xs) i =
--   if overlaps x i then mergeIntervalIn xs (merge x i) else x : (mergeIntervalIn xs i)

mergeIntervals :: [Interval] -> [Interval]
mergeIntervals l =
  case uncons $ sort l of
    Nothing -> []
    Just (hd, rest) ->
      (uncurry (:)) $
        foldl'
          ( \cases
              (curr, l') next
                | canMerge curr next -> (merge curr next, l')
                | otherwise -> (next, curr : l')
          )
          (hd, [])
          rest

clampTo :: Interval -> Interval -> Maybe Interval
clampTo i1@(a, b) i2@(lo, hi)
  | overlaps i1 i2 = Just (max a lo, min b hi)
  | otherwise = Nothing

-- | clampTo
-- >>> clampTo (minBound, 5) (4, 10)
-- Just (4,5)
-- >>> clampTo (minBound, 5) (12, 15)
-- Nothing
-- >>> clampTo (minBound, 5) (0, 5)
-- Just (0,5)
-- >>> clampTo (5, maxBound) (0, 5)
-- Just (5,5)
-- >>> clampTo (5, maxBound) (5, 5)
-- Just (5,5)

-- OK, we will split an interval based on the lt / gt behavior
unstep :: Interval -> Instruction -> [Interval]
unstep (lo, hi) (Add m (Nothing)) = [mkInterval (lo - m) (hi - m)]
unstep (lo, hi) (Add m (Just (LessThan n))) =
  -- envision (minBound, maxBound) operating on this
  -- (minBound, n - 1) is transformed to (minBound, n - 1 + m)
  -- (n, maxBound) is not transformed, stays (n, maxBound)
  -- so (minBound, n - 1 + m) clamp to (lo, hi) --> (a, b)
  -- transformed from (a - m, b - m)
  -- (n, maxBound) clamp to (lo, hi) > stays (lo, hi)
  let left = (\(x, y) -> mkInterval (x - m) (y - m)) <$> clampTo (minBound, n - 1 + m) (lo, hi)
      right = clampTo (n, maxBound) (lo, hi)
   in mergeIntervals $ catMaybes [left >>= clampTo (minBound, n - 1), right]
unstep (lo, hi) (Add m (Just (GreaterThan n))) =
  -- this is the same as LessThan but reversed
  let left = clampTo (minBound, n) (lo, hi)
      right = (\(x, y) -> mkInterval (x - m) (y - m)) <$> clampTo (n + 1 + m, maxBound) (lo, hi)
   in mergeIntervals $
        catMaybes
          [left, right >>= clampTo (n + 1, maxBound)]
unstep (lo, hi) (Minus m (Nothing)) = [mkInterval (m - hi) (m - lo)]
unstep (lo, hi) (Minus m (Just (LessThan n))) =
  -- again envision (minBound, maxBound) is being transformed by this statement
  -- (minBound, n - 1) (n, maxBound)
  -- (minBound, n - 1) ----> (m - (n - 1), maxBound) clamped to (lo, hi)
  -- (n, maxBound) remains the same
  let left = (\(x, y) -> mkInterval (m - x) (m - y)) <$> clampTo (m - n + 1, maxBound) (lo, hi)
      right = clampTo (n, maxBound) (lo, hi)
   in mergeIntervals $ catMaybes [left >>= clampTo (minBound, n - 1), right]
unstep (lo, hi) (Minus m (Just (GreaterThan n))) =
  -- and again this is the same as LessThan but reversed
  -- (minBound, n) (n + 1, maxBound)
  -- (n + 1, maxBound) ----> (minBound, m - n - 1) clamped to (lo, hi)
  let left = clampTo (minBound, n) (lo, hi)
      right = (\(x, y) -> mkInterval (m - x) (m - y)) <$> clampTo (minBound, m - n - 1) (lo, hi)
   in mergeIntervals $ catMaybes [left, right >>= clampTo (n + 1, maxBound)]

-- | unstep
-- >>> unstep (0, 100) (Add 5 (Just (LessThan 15)))
-- [(-5,14),(15,100)]
-- >>> unstep (10, 30) (Add (-20) (Just (LessThan 15)))
-- [(15,30)]
-- >>> unstep (-488,-488) (Minus 2109 (Just (GreaterThan 1055)))
-- [(-488,-488),(2597,2597)]
-- >>> unstep (2381,2381) (Add 1 (Just (GreaterThan 2380)))
-- []
-- >>> unstep (1547,1547) (Add (-8) (Just (GreaterThan 1554)))
-- [(1547,1547),(1555,1555)]
validateRange :: (Int, Int) -> Instruction -> Bool
validateRange (lo, hi) instr =
  all id [inInterval (step n instr) (lo, hi) | (lo', hi') <- unstep (lo, hi) instr, n <- [lo' .. hi']]

-- validateRange' :: (Int, Int) -> Instruction -> Bool
validateRange' :: (Int, Int) -> Instruction -> [(Int, Int, (Int, Int))]
validateRange' (lo, hi) instr =
  [(n, (step n instr), (lo, hi)) | (lo', hi') <- unstep (lo, hi) instr, n <- [lo' .. hi']]

-- | validateRange
-- >>> validateRange (10, 30) (Add 5 (Just (GreaterThan 15)))
-- True
-- >>> validateRange (10, 30) (Add 5 (Just (LessThan 15)))
-- True
-- >>> validateRange (10, 30) (Add (-20) (Just (LessThan 15)))
-- True
-- >>> validateRange' (10, 15) (Add 5 Nothing)
-- [(5,10,(10,15)),(6,11,(10,15)),(7,12,(10,15)),(8,13,(10,15)),(9,14,(10,15)),(10,15,(10,15))]
-- >>> validateRange (10, 30) (Add 5 Nothing)
-- True
-- >>> validateRange (10, 30) (Minus 5 Nothing)
-- True
totalSize :: (Num a, Show a, Ord a) => [(a, a)] -> a
totalSize l = sum $ [hi - lo + 1 | (lo, hi) <- (traceShow (sort l) l)]

part2 :: T.Text -> Int
part2 t =
  totalSize
    $ foldl'
      ( \l instr ->
          let r = mergeIntervals $ concatMap (\interval -> unstep interval instr) l
           in traceShow (show instr ++ " " ++ show (length r)) r
          --  in trace
          --       (show instr ++ ":" ++ show l ++ "-->" ++ show result)
          --       -- (map (\(lo, hi) -> [(instr, interval, "--->", (lo, hi), inInterval (step x instr) interval) | x <- [lo .. hi]]) result)
          --       result
          -- ( trace
          --     ("intervals:" ++ show l ++ " -- instr " ++ show instr)
          --     (traceShow [(x, any (inInterval (step x instr)) intervals) | (lo, hi) <- l, x <- [lo .. hi], let { intervals = unstep (lo, hi) instr }] l)
          -- )
      )
      [(2026, 2026)]
    $ reverse
    $ (parseOrDie instruction) <$> T.splitOn "\n" t
