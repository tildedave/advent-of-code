module Day7 where

import Data.Text qualified as T
import Text.Megaparsec (MonadParsec (try), choice, many, optional)
import Text.Megaparsec.Char (char, string, upperChar)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, parseOrDie)

data GpsInstruction = DistanceFrom T.Text (Int, Int) T.Text | LocatedAt T.Text (Int, Int) | Between T.Text T.Text T.Text deriving (Show)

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
  n <- locationName
  _ <- string " is at "
  x <- gpsCoord
  _ <- char ','
  y <- gpsCoord
  pure $ LocatedAt n (x, y)

betweenInstruction :: Parser GpsInstruction
betweenInstruction =
  do
    l <- locationName
    _ <- string " is between "
    a <- locationName
    _ <- string " and "
    b <- locationName
    pure $ Between l a b

distanceFromInstruction :: Parser GpsInstruction
distanceFromInstruction =
  do
    l <- locationName
    _ <- string " is "
    x <- gpsCoord
    _ <- char ','
    y <- gpsCoord
    _ <- string " from "
    a <- locationName
    pure $ DistanceFrom l (x, y) a

gpsInstruction :: Parser GpsInstruction
gpsInstruction =
  choice
    [ try locatedAtInstruction, -- would love to factor things so I don't need these trys
      try betweenInstruction,
      distanceFromInstruction
    ]

-- | parsing
-- >>> parseOrDie locationName "SHOVEL"
-- "SHOVEL"
-- >>> map (parseOrDie gpsInstruction) (T.splitOn "\n" ("A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"))
-- [LocatedAt "A" (10606,13707),DistanceFrom "B" (17,-161) "A",DistanceFrom "C" (-91,60) "D",LocatedAt "E" (10379,13888),DistanceFrom "G" (0,0) "H",Between "SHOVEL" "F" "C",LocatedAt "F" (9960,13817),Between "D" "E" "B"]

-- I suppose our approach will be dfs / toposort

part1 :: T.Text -> Int
part1 _ = 1

part2 :: T.Text -> Int
part2 _ = 1
