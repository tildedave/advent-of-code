module Day24 where

import Data.Map qualified as M
import Data.Maybe (fromJust, mapMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Debug.Trace (trace)
import Search (dijkstraSearch)
import Util (Coord2d, Direction (East, North, South, West), Grid, add2, bounds, delta2d, gridAt, gridAt_, parseGrid)

-- $setup
-- >>> example = "#.######\n#>>.<^<#\n#.<..<<#\n#>v.><>#\n#<^v^^>#\n######.#"

type ProblemConfig = (Grid Coord2d Char, (Int, Int))

wrapBlizzard :: ProblemConfig -> (Coord2d, Direction) -> (Coord2d, Direction)
wrapBlizzard (_, (xmax, ymax)) ((x, y), dir) =
  if
    | x == 0 -> ((xmax - 1, y), dir)
    | x == xmax -> ((1, y), dir)
    | y == 0 -> ((x, ymax - 1), dir)
    | y == ymax -> ((x, 1), dir)
    | otherwise -> error "impossible"

nextBlizzardPosition :: ProblemConfig -> (Coord2d, Direction) -> (Coord2d, Direction)
nextBlizzardPosition config@(g, _) (bpos, dir) =
  let npos = add2 (delta2d dir) bpos
   in if (gridAt_ npos g == '#')
        then
          wrapBlizzard config (npos, dir)
        else
          (npos, dir)

type SearchState = (Coord2d, S.Set (Coord2d, Direction))

filterFirst :: (Ord a) => a -> S.Set (a, b) -> S.Set (a, b)
filterFirst a = S.takeWhileAntitone ((== a) . fst) . S.dropWhileAntitone ((< a) . fst)

canMoveTo :: ProblemConfig -> Coord2d -> Bool
canMoveTo (grid, _) coord =
  case gridAt coord grid of
    Nothing -> False
    Just '#' -> False
    _ -> True

-- | filterFirst
-- >>> s = (S.fromList [(1,2), (2,3), (2,4), (2,5), (3,7), (4, 9)]) :: (S.Set (Int, Int))
-- >>> filterFirst (2::Int) s
-- fromList [(2,3),(2,4),(2,5)]
neighbors :: ProblemConfig -> SearchState -> [SearchState]
neighbors config state =
  mapMaybe
    ( \c ->
        if S.null (filterFirst c nextBlizzards) && canMoveTo config c
          then
            Just (c, nextBlizzards)
          else Nothing
    )
    [ coord,
      add2 coord (delta2d West),
      add2 coord (delta2d East),
      add2 coord (delta2d North),
      add2 coord (delta2d South)
    ]
  where
    (coord, blizzards) = state
    nextBlizzards = S.map (nextBlizzardPosition config) blizzards

-- OK, the blizzards just repeat, so we can index into an existing cycle
-- rather than re-computing them over and over again.  that will be fast.

showState :: ProblemConfig -> SearchState -> String
showState (grid, (xmax, ymax)) (coord, blizzards) =
  concat
    [ [ if
          | gridAt_ (x, y) grid == '#' -> '#'
          | coord == (x, y) -> '@'
          | S.null blizzardsAtCoord -> '.'
          | S.size blizzardsAtCoord == 1 -> case snd (S.findMin blizzardsAtCoord) of
              West -> '<'
              South -> 'v'
              North -> '^'
              East -> '>'
          | otherwise -> (show $ S.size blizzardsAtCoord) !! 0
      | x <- [0 .. xmax],
        let blizzardsAtCoord = filterFirst (x, y) blizzards
      ]
        ++ ['\n']
    | y <- [0 .. ymax]
    ]

startState :: ProblemConfig -> SearchState
startState (grid, (xmax, _)) =
  ( [(x, 0) | x <- [0 .. xmax], gridAt_ (x, 0) grid == '.'] !! 0,
    S.fromList $
      M.toList $
        M.mapMaybe
          ( \ch ->
              if
                | ch == '>' -> Just East
                | ch == '^' -> Just North
                | ch == 'v' -> Just South
                | ch == '<' -> Just West
                | otherwise -> Nothing
          )
          grid
  )

isGoal :: ProblemConfig -> SearchState -> Bool
isGoal (grid, (_, ymax)) ((x, y), _) =
  y == ymax && gridAt_ (x, y) grid == '.'

parseProblemConfig :: T.Text -> ProblemConfig
parseProblemConfig t =
  let g = parseGrid id t
   in (g, bounds g)

part1 :: T.Text -> Int
part1 t =
  snd $ fromJust $ snd $ dijkstraSearch (startState config) (neighbors config) (isGoal config) (const False)
  where
    config = parseProblemConfig t

-- | Given examples
-- >>> part1 example
-- 18
part2 :: T.Text -> Int
part2 _ = 1
