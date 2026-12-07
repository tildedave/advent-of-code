module Day7 where

import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Text.Megaparsec (choice, many, optional)
import Text.Megaparsec.Char (char, string, upperChar)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, add2, parseOrDie)

data GpsInstruction = DistanceFrom (Int, Int) T.Text | LocatedAt (Int, Int) | Between T.Text T.Text deriving (Show)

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

type GpsMap = M.Map T.Text GpsInstruction

parseInput :: T.Text -> GpsMap
parseInput t =
  foldl'
    (\m (l, a) -> M.insert l a m)
    M.empty
    $ map
      (parseOrDie gpsInstruction)
      (T.splitOn "\n" t)

locate :: GpsMap -> T.Text -> (Int, Int)
locate m l =
  case (fromJust $ M.lookup l m) of
    LocatedAt (x, y) -> (x, y)
    Between l1 l2 -> let (x, y) = add2 (locate m l1) (locate m l2) in (x `div` 2, y `div` 2)
    DistanceFrom (dx, dy) l' -> let (x, y) = locate m l' in add2 (x, y) (dx, dy)

part1 :: T.Text -> String
part1 t = let (x, y) = (locate (parseInput t) "SHOVEL") in show x ++ "," ++ show y

-- | part1
-- >>> part1 "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"
-- "10185,13797"
part2 :: T.Text -> Int
part2 _ = 1
