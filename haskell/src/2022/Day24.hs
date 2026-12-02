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

type ProblemConfig = (Grid Coord2d Char, Int, (Int, Int))

parseProblemConfig :: T.Text -> ProblemConfig
parseProblemConfig t =
  let g = parseGrid id t
      (xmax, ymax) = bounds g
      cycleTime = [x | x <- [1 ..], let { s = blizzardSequence (g, 0, (xmax, ymax)) }, s !! x == s !! 0] !! 0
   in (g, cycleTime, (xmax, ymax))

wrapBlizzard :: ProblemConfig -> (Coord2d, Direction) -> (Coord2d, Direction)
wrapBlizzard (_, _, (xmax, ymax)) ((x, y), dir) =
  if
    | x == 0 -> ((xmax - 1, y), dir)
    | x == xmax -> ((1, y), dir)
    | y == 0 -> ((x, ymax - 1), dir)
    | y == ymax -> ((x, 1), dir)
    | otherwise -> error "impossible"

nextBlizzardPosition :: ProblemConfig -> (Coord2d, Direction) -> (Coord2d, Direction)
nextBlizzardPosition config@(g, _, _) (bpos, dir) =
  let npos = add2 (delta2d dir) bpos
   in if (gridAt_ npos g == '#')
        then
          wrapBlizzard config (npos, dir)
        else
          (npos, dir)

type SearchState = (Coord2d, Int, Part2State)

type BlizzardPositions = S.Set (Coord2d, Direction)

filterFirst :: (Ord a) => a -> S.Set (a, b) -> S.Set (a, b)
filterFirst a = S.takeWhileAntitone ((== a) . fst) . S.dropWhileAntitone ((< a) . fst)

canMoveTo :: ProblemConfig -> Coord2d -> Bool
canMoveTo (grid, _, _) coord =
  case gridAt coord grid of
    Nothing -> False
    Just '#' -> False
    _ -> True

-- | filterFirst
-- >>> s = (S.fromList [(1,2), (2,3), (2,4), (2,5), (3,7), (4, 9)]) :: (S.Set (Int, Int))
-- >>> filterFirst (2::Int) s
-- fromList [(2,3),(2,4),(2,5)]
neighbors :: ProblemConfig -> [BlizzardPositions] -> SearchState -> [SearchState]
neighbors config blizzardSeq (coord, t, p2state) =
  mapMaybe
    ( \c ->
        if S.null (filterFirst c nextBlizzards) && canMoveTo config c
          then
            Just
              ( c,
                t + 1,
                if
                  | snd c == ymax && p2state == FirstTrip -> SecondTrip
                  | snd c == 0 && p2state == SecondTrip -> ThirdTrip
                  | otherwise -> p2state
              )
          else Nothing
    )
    [ coord,
      add2 coord (delta2d West),
      add2 coord (delta2d East),
      add2 coord (delta2d North),
      add2 coord (delta2d South)
    ]
  where
    (_, cycleTime, (_, ymax)) = config
    nextBlizzards = blizzardSeq !! (t + 1 `mod` cycleTime)

-- OK, the blizzards just repeat, so we can index into an existing cycle
-- rather than re-computing them over and over again.  that will be fast.

blizzardSequence :: ProblemConfig -> [BlizzardPositions]
blizzardSequence config@(grid, _, _) =
  let initial =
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
   in iterate (S.map (nextBlizzardPosition config)) initial

-- | Validate cycle time
-- >>> config = parseProblemConfig example
-- >>> (_, t, _) = config
-- >>> s = blizzardSequence config
-- >>> (s !! 0) == (s !! t)
-- True
showState :: ProblemConfig -> [BlizzardPositions] -> SearchState -> String
showState (grid, cycleTime, (xmax, ymax)) blizzards (coord, t, _) =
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
        let blizzardsAtCoord = filterFirst (x, y) (blizzards !! (t `mod` cycleTime))
      ]
        ++ ['\n']
    | y <- [0 .. ymax]
    ]

data Part2State = FirstTrip | SecondTrip | ThirdTrip deriving (Eq, Ord)

startState :: ProblemConfig -> SearchState
startState (grid, _, (xmax, _)) =
  ([(x, 0) | x <- [0 .. xmax], gridAt_ (x, 0) grid == '.'] !! 0, 0, FirstTrip)

isGoalPart1 :: ProblemConfig -> SearchState -> Bool
isGoalPart1 (grid, _, (_, ymax)) ((x, y), _, _) =
  y == ymax && gridAt_ (x, y) grid == '.'

isGoalPart2 :: ProblemConfig -> SearchState -> Bool
isGoalPart2 (grid, _, (_, ymax)) ((x, y), _, p2state) =
  y == ymax && gridAt_ (x, y) grid == '.' && (p2state == ThirdTrip)

part1 :: T.Text -> Int
part1 t =
  snd $ fromJust $ snd $ dijkstraSearch (startState config) (neighbors config blizzards) (isGoalPart1 config) (const False)
  where
    config = parseProblemConfig t
    blizzards = blizzardSequence config

part2 :: T.Text -> Int
part2 t =
  snd $ fromJust $ snd $ dijkstraSearch (startState config) (neighbors config blizzards) (isGoalPart2 config) (const False)
  where
    config = parseProblemConfig t
    blizzards = blizzardSequence config

-- | Given examples
-- >>> part1 example
-- 18
-- >>> part2 example
-- 54
