module Day9 where

import Data.List (intercalate)
import Data.Map qualified as M
import Data.Maybe (mapMaybe)
import Data.Text qualified as T
import Debug.Trace (trace)
import Util (Coord2d, Grid, bounds, gridAt, gridAt_, gridCoords, parseGridContents)

-- six possibilities

data MainboardElem
  = Vertical
  | Horizontal
  | FTrace
  | S7Trace
  | LTrace
  | JTrace
  | Damaged
  | Obstruction
  deriving (Eq)

mainboardElemToChar :: MainboardElem -> Char
mainboardElemToChar Vertical = '|'
mainboardElemToChar Horizontal = '-'
mainboardElemToChar FTrace = 'F'
mainboardElemToChar S7Trace = '7'
mainboardElemToChar LTrace = 'L'
mainboardElemToChar JTrace = 'J'
mainboardElemToChar Damaged = '.'
mainboardElemToChar Obstruction = '#'

parseMainboardElem :: Char -> MainboardElem
parseMainboardElem '|' = Vertical
parseMainboardElem '-' = Horizontal
parseMainboardElem 'F' = FTrace
parseMainboardElem '7' = S7Trace
parseMainboardElem 'L' = LTrace
parseMainboardElem 'J' = JTrace
parseMainboardElem '.' = Damaged
parseMainboardElem '#' = Obstruction
parseMainboardElem _ = error "invalid char"

microsecondsToPrint :: MainboardElem -> Int
microsecondsToPrint Vertical = 2
microsecondsToPrint Horizontal = 3
microsecondsToPrint FTrace = 5
microsecondsToPrint S7Trace = 7
microsecondsToPrint LTrace = 11
microsecondsToPrint JTrace = 13
microsecondsToPrint _ = 0

totalPrintTime :: Grid Coord2d MainboardElem -> Int
totalPrintTime g =
  sum $ (\((x, y), e) -> microsecondsToPrint e * (1 + y + 1000 * x)) <$> M.toList g

parseInput :: T.Text -> Grid Coord2d MainboardElem
parseInput t =
  parseGridContents parseMainboardElem (T.splitOn "\n" t)

-- | totalPrintTime
-- >>> totalPrintTime $ parseInput "F-7\n|#|\nL-J"
-- 50104
-- >>> totalPrintTime $ parseInput "F7F-.....7\n|||F..|L..\n..||FJL-..\n...LJF-..J\nL..7#L..-7\nF..JF-.F7|\n|F7#L..|||\n|||F...JLJ\n||||..---7\nLJLJL----J"
-- 1853455

-- I guess we'll put a bunch of conditionals here (shrug)
potentiallyRepair :: Coord2d -> Grid Coord2d MainboardElem -> Maybe MainboardElem
potentiallyRepair (x, y) g =
  if gridAt_ (x, y) g == Damaged
    then
      let up = gridAt (x, y - 1) g
          down = gridAt (x, y + 1) g
          left = gridAt (x - 1, y) g
          right = gridAt (x + 1, y) g
       in if
            | cannotConnectUp up && cannotConnectLeft left -> Just FTrace
            | cannotConnectDown down && cannotConnectLeft left -> Just LTrace
            | cannotConnectUp up && cannotConnectRight right -> Just S7Trace
            | cannotConnectDown down && cannotConnectRight right -> Just JTrace
            | cannotConnectUp up && cannotConnectDown down -> Just Horizontal
            | cannotConnectLeft left && cannotConnectRight right -> Just Vertical
            | mustConnectLeft left && mustConnectDown down -> Just S7Trace
            | mustConnectRight right && mustConnectDown down -> Just FTrace
            | mustConnectUp up && mustConnectDown down -> Just Vertical
            | mustConnectLeft left && mustConnectRight right -> Just Horizontal
            | mustConnectLeft left && mustConnectUp up -> Just JTrace
            | mustConnectRight right && mustConnectUp up -> Just LTrace
            -- \| (mustConnectRight right || mustConnectDown down) && isUnconnectable left && isUnconnectable up -> Just FTrace
            -- \| (mustConnectRight right || mustConnectUp up) && isUnconnectable left && isUnconnectable down -> Just LTrace
            -- \| (mustConnectLeft left || mustConnectDown down) && isUnconnectable up && isUnconnectable right -> Just S7Trace
            | otherwise -> Nothing
    else
      Nothing
  where
    isUnconnectable a = (a == Nothing || a == Just Obstruction)
    cannotConnectDown a = isUnconnectable a || (a == Just FTrace || a == Just Horizontal || a == Just S7Trace)
    cannotConnectUp a = isUnconnectable a || (a == Just JTrace || a == Just Horizontal || a == Just LTrace)
    cannotConnectLeft a = isUnconnectable a || (a == Just S7Trace || a == Just Vertical || a == Just JTrace)
    cannotConnectRight a = isUnconnectable a || (a == Just FTrace || a == Just Vertical || a == Just LTrace)
    mustConnectLeft a = (a == Just FTrace || a == Just LTrace || a == Just Horizontal)
    mustConnectRight a = (a == Just S7Trace || a == Just JTrace || a == Just Horizontal)
    mustConnectUp a = (a == Just FTrace || a == Just S7Trace || a == Just Vertical)
    mustConnectDown a = (a == Just LTrace || a == Just JTrace || a == Just Vertical)

-- connectsDown :: MainboardElem -> Bool
-- connectsDown trace = trace `elem` [Vertical, FTrace, S7Trace]

-- connectsUp :: MainboardElem -> Bool
-- connectsUp trace = trace `elem` [Vertical, LTrace, JTrace]

-- connectsLeft :: MainboardElem -> Bool
-- connectsLeft trace = trace `elem` [Horizontal, FTrace, LTrace]

-- connectsRight :: MainboardElem -> Bool
-- connectsRight trace = trace `elem` [Horizontal, S7Trace, JTrace]

gridToString :: Grid Coord2d MainboardElem -> String
gridToString g =
  intercalate "\n" [[mainboardElemToChar (gridAt_ (x, y) g) | x <- [0 .. xmax]] | y <- [0 .. ymax]]
  where
    (xmax, ymax) = bounds g

-- this is a step, we will iterate of course.
repairGrid :: Grid Coord2d MainboardElem -> (Grid Coord2d MainboardElem, Int)
repairGrid g =
  let newPlacements =
        mapMaybe
          (\c -> potentiallyRepair c g >>= (\e -> Just (c, e)))
          (gridCoords g)
   in (M.union (M.fromList newPlacements) g, length newPlacements)

part1 :: T.Text -> Int
part1 t =
  let finalGrid =
        fst $
          ( ( dropWhile (\(_, n) -> n > 0) $
                iterate (\(g, _) -> repairGrid g) ((parseInput t), 1)
            )
              !! 0
          )
   in totalPrintTime finalGrid

-- | part1
-- >>> part1 "...#..\n......\nF...F.\nL..7..\n......\n...#.."
-- 290521
-- >>> part1 "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n.........."
-- 1853455
part2 :: T.Text -> Int
part2 _ = 1
