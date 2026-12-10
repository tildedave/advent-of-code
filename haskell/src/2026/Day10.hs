module Day10 where

import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Search (aStar, dijkstraSearch)
import Util (Coord2d, Direction (East, North, South, West), Grid, add2, cardinalNeighbors, gridAt, gridAt_, manhattanDistance, parseGrid)

robotPositions :: Grid Coord2d Char -> [Coord2d]
robotPositions g =
  M.keys $ M.filter (== '@') g

-- for part 2, seems incredibly clear that the instruction is going to move
-- all robots.  this is just that one little section of VVVVVV.
-- (thankfully that doesn't seem too bad but I might be coping :-) after
-- yesterday I need something a bit more chill)

-- for part 1, we can just search one robot at a time.

-- $setup
-- >>> example = "###################\n#@#...#@....#@....#\n#.#.#.#.###.#.#####\n#...#.#.#.#.#.#...#\n#.#####.#.#.#.#.#.#\n#....S#...#S#...#S#\n###################\n\n\n#########################\n#@..#.#@....#@..#.#@....#\n#.###.#.#####.#.#.#####.#\n#.....#.#...#.#.#.#.#...#\n#####.#.#.###.###.#.#.###\n#....S#....S#....S#....S#\n#########################\n\n\n#########################\n#@..#...#@....#.#@......#\n#.#.#.#.#.#####.#.#.#####\n#.#...#.#.#.....#.#.....#\n#.#######.#.###.#.#####.#\n#...#...#.#...#.#.#...#.#\n#.#.#.###.###.#.#.###.#.#\n#.#....S#.....#S#...#..S#\n#########################"

parseInput :: T.Text -> [Grid Coord2d Char]
parseInput t = parseGrid id <$> (T.splitOn "\n\n" t)

neighborsPart1 :: Grid Coord2d Char -> Coord2d -> [Coord2d]
neighborsPart1 g pos =
  [n | n <- cardinalNeighbors g pos, gridAt_ n g /= '#']

solvePart1 :: Grid Coord2d Char -> Int
solvePart1 g =
  sum $ [snd $ fromJust $ snd $ dijkstraSearch start (neighborsPart1 g) (== goal) (const False) | (start, goal) <- zip starts goals]
  where
    starts = (M.keys $ M.filter (== '@') g)
    goals = (M.keys $ M.filter (== 'S') g)

part1 :: T.Text -> Int
part1 t =
  product [solvePart1 grid | grid <- grids]
  where
    grids = parseInput t

-- | Given example
-- >>> part1 example
-- 48384
-- >>> part2 example
-- 11424
allMove :: Grid Coord2d Char -> [Coord2d] -> Direction -> [Coord2d]
allMove g coords dir =
  [if gridAt (nx, ny) g == Just '#' then (x, y) else (nx, ny) | (x, y) <- coords, let (nx, ny) = add2 delta (x, y)]
  where
    delta = case dir of North -> (0, -1); South -> (0, 1); East -> (1, 0); West -> (-1, 0)

neighborsPart2 :: Grid Coord2d Char -> [Coord2d] -> [[Coord2d]]
neighborsPart2 g pos =
  map (allMove g pos) [North, South, East, West]

heuristicPart2 :: [Coord2d] -> [Coord2d] -> Int
heuristicPart2 goals coords =
  maximum $ (uncurry manhattanDistance) <$> zip goals coords

solvePart2 :: Grid Coord2d Char -> Int
solvePart2 g =
  snd $ fromJust $ snd $ aStar starts (neighborsPart2 g) (== goals) (heuristicPart2 goals) (const False)
  where
    starts = (M.keys $ M.filter (== '@') g)
    goals = (M.keys $ M.filter (== 'S') g)

part2 :: T.Text -> Int
part2 t = product [solvePart2 grid | grid <- grids]
  where
    grids = parseInput t
