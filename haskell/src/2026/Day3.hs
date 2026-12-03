module Day3 where

import Data.List (sort)
import Data.Map qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Util (Coord2d, bounds, gridAt, parseGrid)

numSquares :: M.Map Coord2d Char -> Int
numSquares grid =
  length $
    [ ((x, y), (x + l, y), (x, y + l), (x + l, y + l))
    | x <- [0 .. xmax],
      y <- [0 .. ymax],
      l <- [1 .. xmax],
      not (l == 0),
      x + l <= xmax,
      y + l <= ymax,
      gridAt (x, y) grid == Just '#',
      gridAt (x, y + l) grid == Just '#',
      gridAt (x + l, y) grid == Just '#',
      gridAt (x + l, y + l) grid == Just '#'
    ]
  where
    (xmax, ymax) = bounds grid

numRotatedSquares :: M.Map Coord2d Char -> Int
numRotatedSquares grid =
  length $
    S.fromList
      [ sort [(x, y), (x + l1, y + l2), (x + l1 + l2, y + l2 - l1), (x + l2, y - l1)]
      | x <- [0 .. xmax],
        y <- [0 .. ymax],
        l <- [1 .. xmax + ymax],
        l1 <- [0 .. l],
        let l2 = l - l1,
        gridAt (x, y) grid == Just '#',
        gridAt (x + l1, y + l2) grid == Just '#',
        gridAt (x + l1 + l2, y + l2 - l1) grid == Just '#',
        gridAt (x + l2, y - l1) grid == Just '#'
      ]
  where
    (xmax, ymax) = bounds grid

rotatedSquares grid =
  S.fromList $
    [ sort [(x, y), (x + l1, y + l2), (x + l1 + l2, y + l2 - l1), (x + l2, y - l1)]
    | x <- [0 .. xmax],
      y <- [0 .. ymax],
      l <- [1 .. xmax + ymax],
      l1 <- [0 .. l],
      let l2 = l - l1,
      gridAt (x, y) grid == Just '#',
      gridAt (x + l1, y + l2) grid == Just '#',
      gridAt (x + l1 + l2, y + l2 - l1) grid == Just '#',
      gridAt (x + l2, y - l1) grid == Just '#'
    ]
  where
    (xmax, ymax) = bounds grid

showSquare l grid =
  concat [[if (x, y) `elem` l then '#' else '.' | x <- [0 .. xmax]] ++ ['\n'] | y <- [0 .. ymax]]
  where
    (xmax, ymax) = bounds grid

-- | part1
-- >>> part1 "#.#.#\n.....\n#.#.#\n.....\n#.#.#"
-- 5
-- >>> part1 "#...#..\n.......\n..#...#\n.......\n#...#..\n.......\n..#...#"
-- 2
-- >>> part1 "#####\n#####\n#####\n#####\n#####"
-- 30
part1 :: T.Text -> Int
part1 = numSquares . parseGrid id

-- | part2
-- >>> part2 ".#...\n....#\n.....\n#....\n...#."
-- 1
-- >>> part2 "..#....\n....#..\n.#....#\n...#...\n#....#.\n..#....\n....#.."
-- 6
-- >>> part2 "#.###\n.##.#\n##.##\n.#.#.\n.##.#"
-- 5
-- >>> part2 "#######\n#######\n#######\n#######\n#######\n#######\n#######"
-- 196
part2 :: T.Text -> Int
part2 = numRotatedSquares . parseGrid id
