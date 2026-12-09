module Day7 where

import Data.List (intercalate)
import Data.Map qualified as M
import Data.Text qualified as T
import System.Process (readProcess)
import Text.Megaparsec (choice, many, optional)
import Text.Megaparsec.Char (char, string, upperChar)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, parseOrDie)

data GpsInstruction = DistanceFrom (Int, Int) T.Text | LocatedAt (Int, Int) | Between T.Text T.Text deriving (Show, Eq, Ord)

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
    pure $ Between (min a b) (max a b)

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

type GpsMap = M.Map T.Text [GpsInstruction]

parseInput :: T.Text -> GpsMap
parseInput t =
  M.fromListWith (++) $
    (\(l, i) -> (l, [i]))
      <$> map
        (parseOrDie gpsInstruction)
        (T.splitOn "\n" t)

part1 :: T.Text -> IO String
part1 t = runLpSolve (parseInput t) "SHOVEL"

-- | part1
-- >>> part1 "A is at 10606,13707\nB is +17,-161 from A\nC is -91,+60 from D\nE is at 10379,13888\nG is +0,-0 from H\nSHOVEL is between F and C\nF is at 9960,13817\nD is between E and B"
-- "10185,13797"

-- OK, we can try lp_solve

xvar :: T.Text -> String
xvar l = T.unpack l ++ "_x"

yvar :: T.Text -> String
yvar l = T.unpack l ++ "_y"

instrToLpSolve :: T.Text -> GpsInstruction -> [Char]
instrToLpSolve l1 (DistanceFrom (dx, dy) l2) =
  xvar l1
    ++ " = "
    ++ xvar l2
    ++ " "
    ++ (if dx < 0 then ("- " ++ show (-dx)) else "+ " ++ (show dx))
    ++ ";\n"
    ++ yvar l1
    ++ " = "
    ++ yvar l2
    ++ " "
    ++ (if dy < 0 then ("- " ++ show (-dy)) else "+ " ++ (show dy))
    ++ ";"
instrToLpSolve l1 (LocatedAt (x, y)) =
  xvar l1
    ++ " = "
    ++ (show x)
    ++ ";\n"
    ++ yvar l1
    ++ " = "
    ++ (show y)
    ++ ";"
instrToLpSolve l1 (Between l2 l3) =
  "2 * "
    ++ xvar l1
    ++ " = "
    ++ xvar l2
    ++ " + "
    ++ xvar l3
    ++ ";"
    ++ "\n"
    ++ "2 * "
    ++ yvar l1
    ++ " = "
    ++ yvar l2
    ++ " + "
    ++ yvar l3
    ++ ";"

toLpSolve :: GpsMap -> String
toLpSolve m =
  "max: X_x X_y;\n" ++ constraints
  where
    constraints = intercalate "\n" [instrToLpSolve l instr | (l, instrl) <- M.toList m, instr <- instrl]

runLpSolve :: GpsMap -> String -> IO String
runLpSolve m needle = do
  t <- T.pack <$> readProcess "/opt/homebrew/bin/lp_solve" [] (toLpSolve m)
  let xlines =
        map (\t' -> last (T.splitOn " " t')) $
          filter
            (\t' -> (T.unpack (T.take (1 + length needle) t')) == needle ++ "_")
            (T.splitOn "\n" t)
  case xlines of
    [x_x, x_y] -> pure $ T.unpack x_x ++ "," ++ T.unpack x_y
    _ -> error "impossible"

-- pure xlines

-- let xxline = filter

-- lp solve carries me home

part2 :: T.Text -> IO String
part2 t = runLpSolve (parseInput t) "X"
