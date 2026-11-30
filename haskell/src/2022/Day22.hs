module Day22 where

import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Debug.Trace (trace)
import Text.Megaparsec (choice, some)
import Text.Megaparsec.Char (char)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (Coord2d, Grid, Parser, bounds, fst3, gridAt, parseGrid, parseOrDie)

-- OK this was one of my favorite problems when I did it in Clojure
-- That said I feel like my solution for it was a bit complex, and it took me
-- two nights. I will try something that is in spirit similar, e.g. not
-- hardcoding the answer for the puzzle input.  (I could of course do that.)

-- It feels like every coord (x,y) has the same value / grid size.
-- Then the challenge is stepping off a face, what is your destination face?
-- I spent most of my Clojure code building a transition map between faces.
-- I have to believe I have to it more simply on take 2.

data Direction = Rightwards | Upwards | Downwards | Leftwards deriving (Show)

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
  ([(0, y) | y <- [0 ..], M.member (0, y) (fst3 config)] !! 0, Rightwards)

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
part1 t = _part1 t 100

part2 :: T.Text -> Int
part2 _ = 1
