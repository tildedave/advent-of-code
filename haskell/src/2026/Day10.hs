module Day10 where

import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Set qualified as S
import Data.Text qualified as T
import Debug.Trace (trace, traceShow)
import Search (dijkstraSearch)
import Util (Coord2d, Grid, Neighbors (neighbors), cardinalNeighbors, gridAt_, parseGrid)

robotPositions :: Grid Coord2d Char -> [Coord2d]
robotPositions g =
  M.keys $ M.filter (== '@') g

-- we don't need this because robots are always isolated into different regions
-- floodFill :: Grid Coord2d Char -> Coord2d -> S.Set Coord2d -> S.Set Coord2d
-- floodFill g pos visited =
--   foldl'
--     ( \visited' n ->
--         if
--           | (gridAt_ n g == '#') -> visited'
--           | (S.member n visited') -> visited'
--           | otherwise -> floodFill g n (S.insert n visited')
--     )
--     visited
--     neighbors
--   where
--     neighbors = cardinalNeighbors g pos

-- data SearchState = SearchState {positions :: [Coord2d]}

-- for part 2, seems incredibly clear that the instruction is going to move
-- all robots.  this is just that one little section of VVVVVV.
-- (thankfully that doesn't seem too bad but I might be coping :-) after
-- yesterday I need something a bit more chill)

-- for part 1, we can just search one robot at a time.

-- neighborsPart1 :: Grid Coord2d Char -> [Coord2d] -> [Coord2d]

-- robotNeighbors

parseInput :: T.Text -> [Grid Coord2d Char]
parseInput t = parseGrid id <$> (T.splitOn "\n\n" t)

neighborsPart1 :: Grid Coord2d Char -> Coord2d -> [Coord2d]
neighborsPart1 g pos =
  [n | n <- cardinalNeighbors g pos, gridAt_ n g /= '#']

solveRegion :: Grid Coord2d Char -> Int
solveRegion g =
  sum $ [snd $ fromJust $ snd $ dijkstraSearch start (neighborsPart1 g) (\c -> gridAt_ c g == 'S') (const False) | start <- robotPositions g]

part1 :: T.Text -> Int
part1 t =
  product [solveRegion grid | grid <- grids]
  where
    grids = parseInput t

part2 :: T.Text -> Int
part2 = part1
