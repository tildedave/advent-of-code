module Day12 where

import Data.Map qualified as M
import Data.Maybe (catMaybes)
import Data.Text qualified as T
import Debug.Trace (trace, traceShow)
import Search (dijkstraSearch, dijkstraSearchWithDistance)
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

type Distances = M.Map Direction (M.Map Direction Int)

-- OK so a general position is like ([(0, 1), (1, 0), (2, 3)], North)

type GeneralPosition = ([Coord2d], Direction)

-- OK we need a distance depth map - something like
-- first code the step 1 and see how we can
-- Depth -> Char -> (Int, Int) (int, int) -> int

-- depthOneSteps :: Grid Coord2d Char -> (M.Map Char Distances) -> M.Map (GeneralPosition, GeneralPosition) Int
-- depthOneSteps

-- >>> mundaneModeSteps (snd $ parsedExample M.! 'T')
-- fromList [((West,West),0),((West,East),6),((West,North),8),((West,South),4),((East,West),6),((East,East),0),((East,North),4),((East,South),4),((North,West),8),((North,East),4),((North,North),0),((North,South),6),((South,West),4),((South,East),4),((South,North),6),((South,South),0)]
-- >>> mundaneModeSteps (snd $ parsedExample M.! '9')
-- fromList [((West,West),0),((East,East),0),((North,North),0),((South,South),0)]

-- OK, I imagine we can _also_ big step through recursive modes, but we need to understand the distances beneath us
-- OK, yes, this will be important.  for recursive mode we need to know the distance between any two edge pieces

-- recursiveModeSteps :: Grid Coord2d Char -> Int -> M.Map Int (M.Map (Direction, Direction) Int)

-- It seems like there are not many realistic places to start from the west, which is interesting.
-- Probably that makes this whole thing tractable
-- OK it seems like every grid only has 4 possible entrances/exits which makes this not insane to code
-- I think that means we can be kind of naive in our representation?
-- representation is (x, y) in mundane mode
-- representation is (room, (x, y)) in recursive mode.  but you can't get to all those rooms necessarily.  need some map to valid exits at a depth

data ProblemConfig = ProblemConfig
  { layout :: M.Map Char (Grid Coord2d Char, Grid Coord2d Char),
    gridSize :: (Int, Int)
  }
  deriving (Show)

directionToCoord :: ProblemConfig -> Direction -> Coord2d
directionToCoord (ProblemConfig _ (xmax, ymax)) dir =
  case dir of
    North -> (xmax `div` 2, 0)
    South -> (xmax `div` 2, ymax)
    West -> (0, ymax `div` 2)
    East -> (xmax, ymax `div` 2)

example' :: T.Text
example' = "Room \"T\":\n\n92tt9\n2929t\nTTt2T\nttt29\n99t9t\n\n##.##\n##..#\n..#..\n#...#\n##.##\n\n\nRoom \"t\":\n\nt9tt9\n9t2tt\nt9t9t\ntt22t\n9tt29\n\n##.##\n##..#\n..#..\n#..##\n##.##\n\n\nRoom \"9\":\n\n92229\nttt9t\nt2ttt\nt9t29\n9tt9t\n\n##.##\n###.#\n..#..\n#.###\n##.##\n\n\nRoom \"2\":\n\n92299\n222t2\n222t2\n9t222\n29229\n\n##.##\n#..##\n..#..\n##..#\n##.##\n"

exampleConfig' :: ProblemConfig
exampleConfig' = parseProblemConfig example'

-- exit :: ProblemConfig -> Char -> Int -> Direction -> [[Coord2d]]
-- exit config@(ProblemConfig m mundaneDistances (xmax, ymax)) room depth dir =
--   if
--     | depth == 0 -> [[directionToCoord config dir]]
--     | depth == 1 ->
--         -- anything along the border where the thing connects to
--         -- something else (?)
--         -- of course many of these "entrances" are garbage and we need to filter
--         -- them out
--         let g = fst (m M.! room)
--             entrance = directionToCoord config dir
--          in [(x, y) : o | (x, y) <- borders, M.member entrance (mundaneDistances M.! ((g M.! (x, y)))), let options = (exit config (g M.! (x, y)) (depth - 1) dir), o <- options]
--     | otherwise -> error "brain hurts too much to code this"
--   where
--     borders = case dir of
--       North -> [(x, 0) | x <- [0 .. xmax]]
--       South -> [(x, ymax) | x <- [0 .. xmax]]
--       West -> [(0, y) | y <- [0 .. ymax]]
--       East -> [(xmax, y) | y <- [0 .. ymax]]

startMapping :: (Integral a, Integral b) => (a, b) -> M.Map Direction (a, b)
startMapping (xmax, ymax) = M.fromList [(North, (xmax `div` 2, 0)), (South, (xmax `div` 2, ymax)), (West, (0, ymax `div` 2)), (East, (xmax, ymax `div` 2))]

-- can "big step" through mundane modes instead of running an actual search
-- so this is saying that on mundane mode, if you're on a particular room ("t"), going from West / North is N steps
mundaneModeDistances :: (Int, Int) -> Grid Coord2d Char -> Distances
mundaneModeDistances bnds g =
  let mapping = startMapping bnds
      distanceMapping = M.map (\start -> fst $ dijkstraSearch start (\c -> filter (\n -> gridAt_ n g == '.') $ cardinalNeighbors g c) (const False) (const False)) mapping
   in M.filter (not . null) $
        M.fromList $
          [(source, M.fromList $ catMaybes [(\d -> (dest, d)) <$> (M.lookup (mapping M.! dest) (distanceMapping M.! source)) | dest <- M.keys mapping, dest /= source]) | source <- M.keys mapping]

recursiveModeDistances :: (Int, Int) -> Grid Coord2d Char -> M.Map Char Distances -> Distances
recursiveModeDistances bnds g lowerDistances =
  -- per reddit these are always only four valid "doors" and they're the same at every level.  very convenient
  let mapping = startMapping bnds
      distanceMapping =
        M.mapWithKey
          ( \direction start ->
              fst $
                dijkstraSearchWithDistance
                  (direction, start)
                  ( \me@(side, coord@(x, y)) ->
                      -- OK, we're at coord, direction side.  we can go
                      -- north/south/east/west from this (maybe).  west <->
                      -- east is just a 1 step for example
                      -- built-in neighbors are not super useful because we
                      -- need to know which of them are north/south/east/west etc
                      let curr = g M.! coord
                          myDistances = (M.lookup side (lowerDistances M.! curr))
                          neighbors =
                            filter
                              (\((_, c), _) -> M.member c g)
                              $ catMaybes
                              $ sequence
                                <$> [ ((South, (x, y - 1)), (+ 1) <$> (myDistances >>= (M.lookup North))),
                                      ((North, (x, y + 1)), (+ 1) <$> (myDistances >>= (M.lookup South))),
                                      ((East, (x - 1, y)), (+ 1) <$> (myDistances >>= (M.lookup West))),
                                      ((West, (x + 1, y)), (+ 1) <$> (myDistances >>= (M.lookup East))),
                                      -- these are important to step to the end of the last cell.
                                      -- (we actually probably could only include them on the borders.)
                                      ((East, (x, y)), myDistances >>= (M.lookup East)),
                                      ((South, (x, y)), myDistances >>= (M.lookup South)),
                                      ((North, (x, y)), myDistances >>= (M.lookup North)),
                                      ((West, (x, y)), myDistances >>= (M.lookup West))
                                    ]
                       in trace ("neighbors of " ++ show me ++ " (" ++ show curr ++ ") --> " ++ show neighbors) neighbors
                  )
                  (const False)
                  (const False)
          )
          mapping
      result =
        M.filter (not . null) $
          M.fromList $
            [ ( source,
                M.fromList $
                  catMaybes [(\d -> (dest, d)) <$> (M.lookup (dest, mapping M.! dest) (distanceMapping M.! source)) | dest <- M.keys mapping, dest /= source]
              )
            | source <- M.keys (trace ("distance mapping: " ++ show distanceMapping) mapping)
            ]
   in trace ("result is: " ++ show result) result

parseProblemConfig :: T.Text -> ProblemConfig
parseProblemConfig t =
  let m = parseInput t
      (xmax, ymax) = bounds (fst $ M.elems m !! 0)
   in ProblemConfig {layout = m, gridSize = (xmax, ymax)}

parseMundaneDifferences :: ProblemConfig -> M.Map Char Distances
parseMundaneDifferences (ProblemConfig m (xmax, ymax)) =
  M.fromList $ (\c -> (c, mundaneModeDistances (xmax, ymax) (snd (m M.! c)))) <$> (M.keys m)

parseNextLevel :: ProblemConfig -> M.Map Char Distances -> M.Map Char Distances
parseNextLevel (ProblemConfig m (xmax, ymax)) lowerDistances =
  M.fromList $ (\c -> (c, recursiveModeDistances (xmax, ymax) (fst (m M.! c)) lowerDistances)) <$> (M.keys m)

parseN :: (Eq t, Num t) => ProblemConfig -> t -> M.Map Char Distances
parseN config depth =
  if depth == 0
    then
      parseMundaneDifferences config
    else
      parseNextLevel config (parseN config (depth - 1))

-- | some tests
-- >>> config = parseProblemConfig example
-- >>> nextLevel = parseNextLevel config (parseMundaneDifferences config)
-- >>> (parseMundaneDifferences config) M.! 'T'
-- fromList [(West,fromList [(East,6),(North,8),(South,4)]),(East,fromList [(West,6),(North,4),(South,4)]),(North,fromList [(West,8),(East,4),(South,6)]),(South,fromList [(West,4),(East,4),(North,6)])]
-- >>> ((nextLevel M.! 'T') M.! West) M.! East
-- 40
printLayout :: M.Map Char (Grid Coord2d Char, Grid Coord2d Char) -> Char -> Int -> String
printLayout m room depth =
  -- will only print the top row?
  if depth == 0
    then
      [g M.! (0, y) | let g = fst $ (m M.! room), let (_, ymax) = bounds g, y <- [0 .. ymax]]
    else
      concat [printLayout m (g M.! (0, y)) (depth - 1) | let g = fst $ (m M.! room), let (_, ymax) = bounds g, y <- [0 .. ymax]]

-- >>> parseInput example
part1 :: T.Text -> Int
part1 _ = 1

-- let config = parseProblemConfig t
--  in traceShow (exit config 'T' 1 West) 1
