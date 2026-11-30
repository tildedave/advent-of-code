module Day22 where

import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Set qualified as S
import Data.Text qualified as T
import Text.Megaparsec (choice, some)
import Text.Megaparsec.Char (char)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (Coord2d, Grid, Parser, bounds, fst3, gridAt, parseGrid, parseOrDie)

-- OK this was one of my favorite problems when I did it in Clojure
-- That said I feel like my solution for it was a bit complex, and it took me
-- two nights.

data Direction = Rightwards | Upwards | Downwards | Leftwards deriving (Show, Eq, Ord)

data Instruction = TurnRight | TurnLeft | Forward Int deriving (Show)

type ProblemConfig = (Grid Coord2d Char, Int, (Int, Int))

parseInput :: Int -> T.Text -> (ProblemConfig, [Instruction])
parseInput gridSize t =
  ((M.filter (\ch -> not (ch == ' ')) grid, gridSize, bounds grid), instructions)
  where
    splitInput = T.splitOn "\n\n" t
    grid = parseGrid id (splitInput !! 0)
    instructions = parseOrDie (some parseInstruction) (splitInput !! 1)

-- $setup
-- >>> let gridStr = "        ...#\n        .#..\n        #...\n        ....\n...#.......#\n........#...\n..#....#....\n..........#.\n        ...#....\n        .....#..\n        .#......\n        ......#."
-- >>> let (exampleConfig, _) = parseInput 4 gridStr
-- >>> let exampleInput = "        ...#\n        .#..\n        #...\n        ....\n...#.......#\n........#...\n..#....#....\n..........#.\n        ...#....\n        .....#..\n        .#......\n        ......#.\n\n10R5L5R10L4R5L5"

parseInstruction :: Parser Instruction
parseInstruction =
  choice
    [ (Forward <$> L.decimal),
      (TurnRight <$ char 'R'),
      (TurnLeft <$ char 'L')
    ]

-- | parseInstructions
-- >>> parseOrDie (some parseInstruction) "10R5L5R10L4R5L5"
-- [Forward 10,TurnRight,Forward 5,TurnLeft,Forward 5,TurnRight,Forward 10,TurnLeft,Forward 4,TurnRight,Forward 5,TurnLeft,Forward 5]
walkPart1 :: ProblemConfig -> Direction -> Int -> Coord2d -> Coord2d
walkPart1 config@(grid, _, (xmax, ymax)) dir numSteps (x, y) =
  if numSteps == 0
    then
      (x, y)
    else
      let (nx, ny) =
            [ (x', y')
            | n <- [1 ..],
              let x' = (x + dx * n) `mod` (xmax + 1),
              let y' = (y + dy * n) `mod` (ymax + 1),
              M.member (x', y') grid
            ]
              !! (0)
       in if '#' == (fromJust $ (gridAt (nx, ny) grid))
            then
              (x, y)
            else
              walkPart1 config dir (numSteps - 1) (nx, ny)
  where
    (dx, dy) = case dir of
      Leftwards -> (-1, 0)
      Upwards -> (0, -1)
      Downwards -> (0, 1)
      Rightwards -> (1, 0)

-- | walkPart1
-- >>> walkPart1 exampleConfig Upwards 1 (2, 4)
-- (2,7)
-- >>> walkPart1 exampleConfig Leftwards 1 (0, 4)
-- (0,4)
-- >>> walkPart1 exampleConfig Leftwards 1 (0, 5)
-- (11,5)
turnLeft :: Direction -> Direction
turnLeft Leftwards = Downwards
turnLeft Downwards = Rightwards
turnLeft Rightwards = Upwards
turnLeft Upwards = Leftwards

turnRight :: Direction -> Direction
turnRight Leftwards = Upwards
turnRight Upwards = Rightwards
turnRight Rightwards = Downwards
turnRight Downwards = Leftwards

process :: ProblemConfig -> (Coord2d, Direction) -> Instruction -> (Coord2d, Direction)
process config (coord, direction) instruction =
  case instruction of
    TurnLeft -> (coord, turnLeft direction)
    TurnRight -> (coord, turnRight direction)
    Forward n -> (walkPart1 config direction n coord, direction)

startPosition :: ProblemConfig -> (Coord2d, Direction)
startPosition config =
  ([(x, 0) | x <- [0 ..], M.member (x, 0) (fst3 config)] !! 0, Rightwards)

_part1 :: T.Text -> Int -> Int
_part1 t gridSize =
  let (config, instructions) = parseInput gridSize t
      ((x, y), dir) = foldl' (process config) (startPosition config) instructions
   in 4 * (x + 1)
        + 1000 * (y + 1)
        + ( case dir of
              Rightwards -> 0
              Downwards -> 1
              Leftwards -> 2
              Upwards -> 3
          )

-- | part1
-- >>> _part1 exampleInput 4
-- 6032
part1 :: T.Text -> Int
part1 t = _part1 t 50

-- part2: we need to categorize a coord as within a grid "section" and if we
-- step between grids, we change orientation, sometimes.
-- all we know are which grids directly connect to one another.
-- https://www.ericburden.work/blog/2022/12/26/advent-of-code-2022-day-22/ hardcodes the cube
-- https://jactl.io/blog/2023/05/08/advent-of-code-2022-day22.html is generic
-- https://github.com/bozdoz/advent-of-code-2022/blob/main/BLOG.md#day-22
-- I guess these are all similar to my generic approach in Clojure.

-- main idea is to create an adjacency map from faces -> direction, other face

coordFace :: Int -> Coord2d -> (Int, Int)
coordFace gridSize (x, y) =
  (x `div` gridSize, y `div` gridSize)

faces :: ProblemConfig -> S.Set (Int, Int)
faces (grid, gridSize, _) =
  S.fromList $ (coordFace gridSize) <$> M.keys grid

type AdjacencyMap = M.Map (Coord2d, Direction) (Coord2d, Direction)

initialAdjacencyMap :: ProblemConfig -> AdjacencyMap
initialAdjacencyMap config =
  M.fromList $
    [(((x, y), Leftwards), ((x - 1, y), Leftwards)) | (x, y) <- faceList, S.member (x - 1, y) f]
      ++ [(((x, y), Rightwards), ((x + 1, y), Rightwards)) | (x, y) <- faceList, S.member (x + 1, y) f]
      ++ [(((x, y), Upwards), ((x, y - 1), Upwards)) | (x, y) <- faceList, S.member (x, y - 1) f]
      ++ [(((x, y), Downwards), ((x, y + 1), Downwards)) | (x, y) <- faceList, S.member (x, y + 1) f]
  where
    f = faces config
    faceList = S.toList f

-- these are the easy connections
-- same idea as Clojure, create the rest of the connections via the
-- sequences Right, Forward, Right and Left, Forward, Left.

stepFaceAdjacencyMap :: ProblemConfig -> AdjacencyMap -> AdjacencyMap
stepFaceAdjacencyMap config initial =
  M.union initial $
    M.fromList $
      [ ((face, dir), (face', turnRight dir'))
      | dir <- dirList,
        face <- faceList,
        not $ M.member (face, dir) initial,
        Just (face', dir') <-
          [ M.lookup (face, (turnRight dir)) initial
              >>= (\(newFace, newDir) -> M.lookup (newFace, (turnLeft newDir)) initial)
          ]
      ]
        ++ [ ((face, dir), (face', turnLeft dir'))
           | dir <- dirList,
             face <- faceList,
             not $ M.member (face, dir) initial,
             Just (face', dir') <-
               [ M.lookup (face, (turnLeft dir)) initial
                   >>= (\(newFace, newDir) -> M.lookup (newFace, (turnRight newDir)) initial)
               ]
           ]
  where
    f = faces config
    faceList = S.toList f
    dirList = [Upwards, Leftwards, Downwards, Rightwards]

-- run stepAdjacencyMap until we get everything (this works)
faceAdjacencyMap :: ProblemConfig -> AdjacencyMap
faceAdjacencyMap config =
  ( dropWhile
      (\m -> S.isProperSubsetOf (M.keysSet m) allFacesAndDirections)
      $ iterate (stepFaceAdjacencyMap config) (initialAdjacencyMap config)
  )
    !! 0
  where
    f = faces config
    faceList = S.toList f
    dirList = [Upwards, Leftwards, Downwards, Rightwards]
    allFacesAndDirections = S.fromList [(face, d) | face <- faceList, d <- dirList]

egressCoords :: ProblemConfig -> ((Int, Int), Direction) -> [(Int, Int)]
egressCoords (_, gridSize, _) ((fx, fy), dir) =
  case dir of
    Upwards -> [(x, gridSize * fy) | x <- [fx * gridSize .. (fx + 1) * gridSize - 1]]
    Rightwards -> [(gridSize * (fx + 1) - 1, y) | y <- [fy * gridSize .. (fy + 1) * gridSize - 1]]
    Leftwards -> [(gridSize * fx, y) | y <- [fy * gridSize .. (fy + 1) * gridSize - 1]]
    Downwards -> [(x, gridSize * (fy + 1) - 1) | x <- [fx * gridSize .. (fx + 1) * gridSize - 1]]

ingressCoords :: ProblemConfig -> ((Int, Int), Direction) -> [(Int, Int)]
ingressCoords config (fcoords, dir) =
  egressCoords config (fcoords, turnLeft $ turnLeft dir)

maybeReverse :: Direction -> Direction -> [a] -> [a]
maybeReverse dir dir' l =
  if
    | dir `elem` [Leftwards, Downwards] ->
        if dir' `elem` [Upwards, Rightwards] then reverse l else l
    | dir `elem` [Upwards, Rightwards] ->
        if dir' `elem` [Leftwards, Downwards] then reverse l else l
    | otherwise -> error "impossible"

coordAdjacencyMap :: ProblemConfig -> AdjacencyMap
coordAdjacencyMap config =
  M.fromList $
    concat
      [ zip
          ((\c -> (c, dir)) <$> (egressCoords config (face, dir)))
          (maybeReverse dir dir' $ (\c -> (c, dir')) <$> (ingressCoords config (face', dir')))
      | ((face, dir), (face', dir')) <- M.toList faceMap
      ]
  where
    faceMap = faceAdjacencyMap config

-- EZ

walkPart2 :: ProblemConfig -> AdjacencyMap -> Int -> (Coord2d, Direction) -> (Coord2d, Direction)
walkPart2 config@(grid, _, _) adjacencyM numSteps ((x, y), dir) =
  if numSteps == 0
    then
      ((x, y), dir)
    else
      let (nx', ny') = (x + dx, y + dy)
          ((nx, ny), nd) =
            if M.member (nx', ny') grid
              then
                ((nx', ny'), dir)
              else fromJust $ M.lookup ((x, y), dir) adjacencyM
       in if
            | '#' == (fromJust $ (gridAt (nx, ny) grid)) -> ((x, y), dir)
            | otherwise -> walkPart2 config adjacencyM (numSteps - 1) $ ((nx, ny), nd)
  where
    (dx, dy) = case dir of
      Leftwards -> (-1, 0)
      Upwards -> (0, -1)
      Downwards -> (0, 1)
      Rightwards -> (1, 0)

processPart2 :: ProblemConfig -> AdjacencyMap -> (Coord2d, Direction) -> Instruction -> (Coord2d, Direction)
processPart2 config adjacencyM (coord, direction) instruction =
  case instruction of
    TurnLeft -> (coord, turnLeft direction)
    TurnRight -> (coord, turnRight direction)
    Forward n -> (walkPart2 config adjacencyM n (coord, direction))

_part2 :: T.Text -> Int -> Int
_part2 t gridSize =
  let (config, instructions) = parseInput gridSize t
      adjacencyM = coordAdjacencyMap config
      ((x, y), dir) = foldl' (processPart2 config adjacencyM) (startPosition config) instructions
   in 4 * (x + 1)
        + 1000 * (y + 1)
        + ( case dir of
              Rightwards -> 0
              Downwards -> 1
              Leftwards -> 2
              Upwards -> 3
          )

-- | part2
-- >>> _part2 exampleInput 4
-- 5031
part2 :: T.Text -> Int
part2 t = _part2 t 50
