module Day12 where

import Data.Map qualified as M
import Data.Maybe (catMaybes, fromJust)
import Data.Text qualified as T
import Search (dijkstraSearch)
import Text.Megaparsec ((<|>))
import Text.Megaparsec.Char (digitChar, lowerChar, space, string, upperChar)
import Util (Coord2d, Direction (East, North, South, West), Grid, bounds, cardinalNeighbors, gridAt_, parseGrid, parseOrDie)

-- $setup
-- >>> example = "Room \"T\":\n\n92tt9\n2929t\nTTt2T\nttt29\n99t9t\n\n##.##\n##..#\n..#..\n#...#\n##.##\n\n\nRoom \"t\":\n\nt9tt9\n9t2tt\nt9t9t\ntt22t\n9tt29\n\n##.##\n##..#\n..#..\n#..##\n##.##\n\n\nRoom \"9\":\n\n92229\nttt9t\nt2ttt\nt9t29\n9tt9t\n\n##.##\n###.#\n..#..\n#.###\n##.##\n\n\nRoom \"2\":\n\n92299\n222t2\n222t2\n9t222\n29229\n\n##.##\n#..##\n..#..\n##..#\n##.##\n"
-- >>> parsedExample = parseInput example

parseRoom :: T.Text -> (Char, (Grid Coord2d Char, Grid Coord2d Char))
parseRoom t =
  let sections = T.splitOn "\n\n" t
   in ( parseOrDie (string "Room \"" *> (lowerChar <|> upperChar <|> digitChar) <* string "\":" <* space) (sections !! 0),
        (parseGrid id (sections !! 1), parseGrid id (sections !! 2))
      )

parseInput :: T.Text -> M.Map Char (Grid Coord2d Char, Grid Coord2d Char)
parseInput t = M.fromList (parseRoom <$> (T.splitOn "\n\n\n" t))

-- can "big step" through mundane modes instead of running an actual search
mundaneModeSteps :: Grid Coord2d Char -> M.Map (Direction, Direction) Int
mundaneModeSteps g =
  let mapping = M.fromList [(North, (xmax `div` 2, 0)), (South, (xmax `div` 2, ymax)), (West, (0, ymax `div` 2)), (East, (xmax, ymax `div` 2))]
      distanceMapping = M.map (\start -> fst $ dijkstraSearch start (\c -> filter (\n -> gridAt_ n g == '.') $ cardinalNeighbors g c) (const False) (const False)) mapping
   in M.fromList $
        catMaybes
          [(\d -> ((source, dest), d)) <$> (M.lookup (mapping M.! dest) (distanceMapping M.! source)) | source <- M.keys mapping, dest <- M.keys mapping]
  where
    (xmax, ymax) = bounds g

-- OK so a general position is like ([(0, 1), (1, 0), (2, 3)], North)
-- OK we need a distance depth map - something like
-- Depth -> Char -> (Int, Int) (int, int) -> int

-- | mundaneModeSteps
-- >>> mundaneModeSteps (snd $ parsedExample M.! 'T')
-- fromList [((West,West),0),((West,East),6),((West,North),8),((West,South),4),((East,West),6),((East,East),0),((East,North),4),((East,South),4),((North,West),8),((North,East),4),((North,North),0),((North,South),6),((South,West),4),((South,East),4),((South,North),6),((South,South),0)]
-- >>> mundaneModeSteps (snd $ parsedExample M.! '9')
-- fromList [((West,West),0),((East,East),0),((North,North),0),((South,South),0)]

-- OK, I imagine we can _also_ big step through recursive modes, but we need to understand the distances beneath us
-- OK, yes, this will be important.  for recursive mode we need to know the distance between any two edge pieces

-- recursiveModeSteps :: Grid Coord2d Char -> Int -> M.Map Int (M.Map (Direction, Direction) Int)

-- >>> parseInput example
part1 :: T.Text -> Int
part1 _ = 1
