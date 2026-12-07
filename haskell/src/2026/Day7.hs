module Day7 where

import Control.Monad (liftM2)
import Data.List (intersect)
import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Debug.Trace (traceShow)
import Text.Megaparsec (choice, many, optional)
import Text.Megaparsec.Char (char, string, upperChar)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, add2, parseOrDie)

data GpsInstruction = DistanceFrom (Int, Int) T.Text | LocatedAt (Int, Int) | Between T.Text T.Text deriving (Show, Eq)

renameInInstruction :: T.Text -> T.Text -> GpsInstruction -> GpsInstruction
renameInInstruction l1 l2 instr =
  case instr of
    DistanceFrom (x, y) l -> if l == l1 then DistanceFrom (x, y) l2 else instr
    LocatedAt _ -> instr
    Between l l' -> Between (if l == l1 then l2 else l) (if l' == l1 then l2 else l')

locationName :: Parser T.Text
locationName = T.pack <$> many upperChar

gpsCoord :: Parser Int
gpsCoord = do
  s <- optional (choice [char '+', char '-'])
  n <- L.decimal
  pure $
    ( if
        | s == Just '+' -> n
        | s == Just '-' -> (-n)
        | otherwise -> n
    )

locatedAtInstruction :: Parser GpsInstruction
locatedAtInstruction = do
  _ <- string " is at "
  x <- gpsCoord
  _ <- char ','
  y <- gpsCoord
  pure $ LocatedAt (x, y)

betweenInstruction :: Parser GpsInstruction
betweenInstruction =
  do
    _ <- string " is between "
    a <- locationName
    _ <- string " and "
    b <- locationName
    pure $ Between a b

distanceFromInstruction :: Parser GpsInstruction
distanceFromInstruction =
  do
    _ <- string " is "
    x <- gpsCoord
    _ <- char ','
    y <- gpsCoord
    _ <- string " from "
    a <- locationName
    pure $ DistanceFrom (x, y) a

gpsInstruction :: Parser (T.Text, GpsInstruction)
gpsInstruction =
  (,)
    <$> locationName
    <*> choice
      [ locatedAtInstruction,
        betweenInstruction,
        distanceFromInstruction
      ]

-- | parsing
-- >>> parseOrDie locationName "SHOVEL"
-- "SHOVEL"
-- >>> map (parseOrDie gpsInstruction) (T.splitOn "\n" ("A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"))
-- [("A",LocatedAt (10606,13707)),("B",DistanceFrom (17,-161) "A"),("C",DistanceFrom (-91,60) "D"),("E",LocatedAt (10379,13888)),("G",DistanceFrom (0,0) "H"),("SHOVEL",Between "F" "C"),("F",LocatedAt (9960,13817)),("D",Between "E" "B")]

-- I suppose our approach will be dfs / toposort

type GpsMap = M.Map T.Text [GpsInstruction]

parseInput :: T.Text -> GpsMap
parseInput t =
  M.fromListWith (++) $
    (\(l, i) -> (l, [i]))
      <$> map
        (parseOrDie gpsInstruction)
        (T.splitOn "\n" t)

locate :: GpsMap -> T.Text -> Maybe (Int, Int)
locate m l =
  case M.lookup l m of
    Nothing -> Nothing
    Just (LocatedAt (x, y) : []) -> Just (x, y)
    Just (Between l1 l2 : []) -> do
      (x, y) <- (liftM2 add2) (locate m l1) (locate m l2)
      pure $ (x `div` 2, y `div` 2)
    Just (DistanceFrom (dx, dy) l' : []) -> do
      (x, y) <- locate m l'
      pure $ add2 (x, y) (dx, dy)
    l' -> error ("I didn't code this yet: " ++ show l')

part1 :: T.Text -> String
part1 t = let (x, y) = fromJust $ (locate (parseInput t) "SHOVEL") in show x ++ "," ++ show y

-- | part1
-- >>> part1 "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"
-- "10185,13797"

-- of course X isn't as easy.  well, we can definitely place a subset of these items.  how many?
-- I suppose this is similar to yesterday.  start with a subset of truth, expand it.

instructionsMentioning :: GpsMap -> T.Text -> [(T.Text, [GpsInstruction])]
instructionsMentioning m l =
  [ (k, a)
  | (k, l') <- (M.assocs m),
    let a =
          filter
            ( \case
                Between l1 l2 -> l == l1 || l == l2
                DistanceFrom _ l1 -> l == l1
                _ -> False
            )
            l',
    length a > 0
  ]

identicalLabels :: GpsMap -> [(T.Text, T.Text)]
identicalLabels m =
  [ (k1, k2)
  | k1 <- M.keys m,
    k2 <- M.keys m,
    k1 < k2,
    length (intersect (fromJust $ M.lookup k1 m) (fromJust $ M.lookup k2 m)) > 0
  ]

mergeIdenticalLabels :: GpsMap -> GpsMap
mergeIdenticalLabels m =
  M.fromListWith (++) $
    [(l', (renameInInstruction l l') <$> instr) | (l, instr) <- M.toList m, let l' = M.findWithDefault l l labels]
  where
    labels = M.fromList $ identicalLabels m

part2 :: T.Text -> String
part2 t = let (x, y) = fromJust $ (locate (parseInput t) "X") in show x ++ "," ++ show y
