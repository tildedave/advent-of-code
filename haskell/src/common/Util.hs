{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-x-partial -Wno-unrecognised-warning-flags #-}

module Util where

import Data.Bifunctor (bimap)
import Data.Char (isSpace)
import Data.Foldable (maximumBy, minimumBy)
import Data.Function (on)
import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Void (Void)
import Text.Megaparsec (Parsec, errorBundlePretty)
import Text.Megaparsec qualified as Parsec

int :: String -> Int
int = read

trim :: String -> String
trim = f . f
  where
    f = reverse . dropWhile isSpace

isqrt :: Int -> Int
isqrt n =
  let result = [x | x <- [0 ..], x * x >= n] !! 0
   in if result * result == n then result else result - 1

-- | isqrt
-- >>> isqrt 9
-- 3
-- >>> isqrt 11
-- 3
compareInt :: (Ord a) => a -> a -> Int
compareInt x y = case compare x y of
  LT -> -1
  GT -> 1
  EQ -> 0

-- | pad
-- >>> pad 10 "boo"
-- "boo       "
-- >>> pad 3 "boom"
-- "boom"
pad :: Int -> String -> String
pad n s = if length s >= n then s else s ++ replicate (n - length s) ' '

-- | modPositive
-- >>> modPositive (-5) 6
-- 1
-- >>> modPositive 13 7
-- 6
modPositive :: Int -> Int -> Int
modPositive n m =
  let r = n `mod` m
   in if r < 0 then modPositive (r + m) m else r

class Neighbors a where
  neighbors :: a -> [a]

type Coord2d = (Int, Int)

manhattanDistance :: Coord2d -> Coord2d -> Int
manhattanDistance (x, y) (a, b) = abs (x - a) + abs (y - b)

-- | parseCoord
-- >>> parseCoord "1,2"
-- (1,2)
-- >>> parseCoord "498,4"
-- (498,4)
parseCoord :: T.Text -> Coord2d
parseCoord = (\l -> (head l, l !! 1)) . map (read . T.unpack) . T.splitOn ","

-- | coordRange
-- >>> coordRange (498,4) (498,6)
-- [(498,4),(498,5),(498,6)]
coordRange :: Coord2d -> Coord2d -> [Coord2d]
coordRange c1 c2 =
  takeWhile (/= c2) (iterate (add2 (dx, dy)) c1) ++ [c2]
  where
    (dx, dy) = bimap (compareInt (fst c2)) (compareInt (snd c2)) c1

type Grid k a = M.Map k a

gridCoords :: Grid k a -> [k]
gridCoords = M.keys

parseGridContents :: (Char -> a) -> [T.Text] -> Grid Coord2d a
parseGridContents f =
  foldr
    ( \(y :: Int, t) acc ->
        foldr
          (\(x :: Int, c) -> M.insert (x, y) c)
          acc
          (zip [0 ..] (map f (T.unpack t)))
    )
    M.empty
    . zip [0 ..]

-- unexpected: maximum works for tuples
-- Note - bounds are inclusive, <= maxx etc
bounds :: Grid Coord2d a -> Coord2d
bounds g = (maximum (fst <$> M.keys g), maximum (snd <$> M.keys g))

parseGrid :: (Char -> a) -> T.Text -> Grid Coord2d a
parseGrid f l = parseGridContents f $ T.splitOn "\n" l

cardinalNeighbors :: Grid Coord2d a -> Coord2d -> [Coord2d]
cardinalNeighbors g (x, y) =
  filter
    (`M.member` g)
    [ (x + 1, y),
      (x - 1, y),
      (x, y + 1),
      (x, y - 1)
    ]

ordinalNeighbors :: Grid Coord2d a -> Coord2d -> [Coord2d]
ordinalNeighbors g (x, y) =
  filter
    (`M.member` g)
    [ (x + 1, y + 1),
      (x + 1, y - 1),
      (x - 1, y + 1),
      (x - 1, y - 1)
    ]

gridAt :: (Ord k) => k -> Grid k a -> Maybe a
gridAt = M.lookup

gridAt_ :: (Ord k) => k -> Grid k a -> a
gridAt_ k g = fromJust $ M.lookup k g

gridFind :: (Ord k, Eq a) => a -> Grid k a -> k
gridFind v m = fst $ M.findMin $ M.filter (== v) m

gridFindAll :: (Ord k, Eq a) => a -> Grid k a -> [k]
gridFindAll v m = fst <$> M.toList (M.filter (== v) m)

data Direction = West | East | North | South deriving (Show, Eq, Ord)

delta2d :: Direction -> (Int, Int)
delta2d West = (-1, 0)
delta2d East = (1, 0)
delta2d North = (0, -1)
delta2d South = (0, 1)

add2 :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
add2 (x, y) (dx, dy) = (x + dx, y + dy)

sub2 :: (Num a, Num b) => (a, b) -> (a, b) -> (a, b)
sub2 (x, y) (dx, dy) = (x - dx, y - dy)

unsnoc :: [b] -> Maybe ([b], b)
unsnoc [] = Nothing
unsnoc l = Just (init l, last l)

allUnique :: (Eq a) => [a] -> Bool
allUnique [] = True
allUnique (x : xs) = (x `notElem` xs) && allUnique xs

allSame :: (Eq a) => [a] -> Bool
allSame [] = True
allSame (x : xs) = all (== x) xs

fst3 :: (a, b, c) -> a
fst3 (a, _, _) = a

snd3 :: (a, b, c) -> b
snd3 (_, b, _) = b

thd3 :: (a, b, c) -> c
thd3 (_, _, c) = c

fst4 :: (a, b, c, d) -> a
fst4 (a, _, _, _) = a

snd4 :: (a, b, c, d) -> b
snd4 (_, b, _, _) = b

thd4 :: (a, b, c, d) -> c
thd4 (_, _, c, _) = c

fth4 :: (a, b, c, d) -> d
fth4 (_, _, _, d) = d

first4 :: (a -> a') -> (a, b, c, d) -> (a', b, c, d)
first4 f (a, b, c, d) = (f a, b, c, d)

second4 :: (b -> b') -> (a, b, c, d) -> (a, b', c, d)
second4 f (a, b, c, d) = (a, f b, c, d)

third4 :: (c -> c') -> (a, b, c, d) -> (a, b, c', d)
third4 f (a, b, c, d) = (a, b, f c, d)

fourth4 :: (d -> d') -> (a, b, c, d) -> (a, b, c, d')
fourth4 f (a, b, c, d) = (a, b, c, f d)

add4 :: (Num a, Num b, Num c, Num d) => (a, b, c, d) -> (a, b, c, d) -> (a, b, c, d)
add4 (a, b, c, d) (da, db, dc, dd) = (a + da, b + db, c + dc, d + dd)

sub4 :: (Num a, Num b, Num c, Num d) => (a, b, c, d) -> (a, b, c, d) -> (a, b, c, d)
sub4 (a, b, c, d) (da, db, dc, dd) = (a - da, b - db, c - dc, d - dd)

mult4 :: (Num a) => (a, a, a, a) -> a -> (a, a, a, a)
mult4 (a, b, c, d) e = (a * e, b * e, c * e, d * e)

divUpper :: (Integral a) => a -> a -> a
divUpper x y = (x + (y - 1)) `div` y

-- | divUpper
-- >>> (3 :: Integer) `divUpper` 4
-- 1
-- >>> (6 :: Integer) `divUpper` 3
-- 2
type Parser = Parsec Void T.Text

parseOrDie :: Parser a -> T.Text -> a
parseOrDie p t =
  case Parsec.parse p "source" t of
    Right x -> x
    Left e -> error $ errorBundlePretty e

mostFrequent :: (Ord a) => [a] -> a
mostFrequent l = fst $ maximumBy (compare `on` snd) $ M.toList $ M.fromListWith (+) $ (\x -> (x, 1 :: Integer)) <$> l

leastFrequent :: (Ord a) => [a] -> a
leastFrequent l = fst $ minimumBy (compare `on` snd) $ M.toList $ M.fromListWith (+) $ (\x -> (x, 1 :: Integer)) <$> l

distinct :: (Ord a) => [a] -> [a]
distinct = S.toList . S.fromList
