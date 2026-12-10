module Day9 where

import Data.List (intercalate)
import Data.Map qualified as M
import Data.Maybe (catMaybes, fromJust, listToMaybe, mapMaybe)
import Data.Sequence (Seq (..), (|>))
import Data.Sequence qualified as Seq
import Data.Set qualified as S
import Data.Text qualified as T
import Debug.Trace (trace)
import Util (Coord2d, Grid, bounds, cardinalNeighbors, gridAt, gridAt_, gridCoords, parseGridContents)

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
  deriving (Eq, Ord)

instance (Show MainboardElem) where
  show Vertical = "|"
  show Horizontal = "-"
  show FTrace = "F"
  show S7Trace = "7"
  show LTrace = "L"
  show JTrace = "J"
  show Damaged = "."
  show Obstruction = "#"

isDamaged :: MainboardElem -> Bool
isDamaged Damaged = True
isDamaged _ = False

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
repairPossibilities :: Coord2d -> Grid Coord2d MainboardElem -> [MainboardElem]
repairPossibilities (x, y) g =
  if gridAt_ (x, y) g == Damaged
    then
      let up = gridAt (x, y - 1) g
          down = gridAt (x, y + 1) g
          left = gridAt (x - 1, y) g
          right = gridAt (x + 1, y) g
       in if
            | cannotConnectUp up && cannotConnectLeft left && canConnectRight right && canConnectDown down -> [FTrace]
            | cannotConnectDown down && cannotConnectLeft left && canConnectUp up && canConnectRight right -> [LTrace]
            | cannotConnectUp up && cannotConnectRight right && canConnectDown down && canConnectLeft left -> [S7Trace]
            | cannotConnectDown down && cannotConnectRight right && canConnectLeft left && canConnectUp up -> [JTrace]
            | cannotConnectUp up && cannotConnectDown down && canConnectLeft left && canConnectRight right -> [Horizontal]
            | cannotConnectLeft left && cannotConnectRight right && canConnectUp up && canConnectDown down -> [Vertical]
            | mustConnectLeft left && mustConnectDown down && notForcedRight right && notForcedUp up -> [S7Trace]
            | mustConnectRight right && mustConnectDown down && notForcedUp up && notForcedLeft left -> [FTrace]
            | mustConnectUp up && mustConnectDown down && notForcedLeft left && notForcedRight right -> [Vertical]
            | mustConnectLeft left && mustConnectRight right && notForcedUp up && notForcedDown down -> [Horizontal]
            | mustConnectLeft left && mustConnectUp up && notForcedRight right && notForcedDown down -> [JTrace]
            | mustConnectRight right && mustConnectUp up && notForcedLeft left && notForcedDown down -> [LTrace]
            | otherwise ->
                catMaybes $
                  [ if canConnectUp up && canConnectLeft left && notForcedRight right && notForcedDown down then Just JTrace else Nothing,
                    if canConnectUp up && canConnectRight right && notForcedLeft left && notForcedDown down then Just LTrace else Nothing,
                    if canConnectUp up && canConnectDown down && notForcedLeft left && notForcedRight right then Just Vertical else Nothing,
                    if canConnectDown down && canConnectLeft left && notForcedRight right && notForcedUp up then Just S7Trace else Nothing,
                    if canConnectDown down && canConnectRight right && notForcedUp up && notForcedLeft left then Just FTrace else Nothing,
                    if canConnectLeft left && canConnectRight right && notForcedUp up && notForcedDown down then Just Horizontal else Nothing
                  ]
    else
      []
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
    notForcedLeft = not . mustConnectLeft
    notForcedRight = not . mustConnectRight
    notForcedDown = not . mustConnectDown
    notForcedUp = not . mustConnectUp
    canConnectUp = not . cannotConnectUp
    canConnectDown = not . cannotConnectDown
    canConnectLeft = not . cannotConnectLeft
    canConnectRight = not . cannotConnectRight

potentiallyRepair :: Coord2d -> Grid Coord2d MainboardElem -> Maybe MainboardElem
potentiallyRepair (x, y) g =
  if gridAt_ (x, y) g == Damaged
    then case repairPossibilities (x, y) g of
      [e] -> Just e
      _ -> Nothing
    else Nothing

-- repairPossibilities :: Grid Coord2d MainboardElem -> Coord2d -> [MainboardElem]
-- repairPossibilities g (x, y) =
--     where up = (x + 1)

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
  intercalate "\n" [[show (gridAt_ (x, y) g) !! 0 | x <- [0 .. xmax]] | y <- [0 .. ymax]]
  where
    (xmax, ymax) = bounds g

visitedToString :: Grid Coord2d MainboardElem -> S.Set Coord2d -> String
visitedToString g s =
  intercalate "\n" [[if S.member (x, y) s then 'x' else '.' | x <- [0 .. xmax]] | y <- [0 .. ymax]]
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

-- the good news seems to be that for my input, the regions that need to be
-- filled in are fairly small.  biggest seems to be ~20.  we can probably just
-- dfs/bfs search here

floodFillDamaged :: Grid Coord2d MainboardElem -> Coord2d -> S.Set Coord2d -> S.Set Coord2d
floodFillDamaged g coord visited =
  foldl'
    (\visited' n -> if S.member n visited' then visited' else floodFillDamaged g n visited')
    (S.insert coord visited)
    (filter (\c -> gridAt c g == Just Damaged) (cardinalNeighbors g coord))

damagedRegions :: Grid Coord2d MainboardElem -> [S.Set Coord2d]
damagedRegions g =
  snd $
    foldl'
      ( \(allPlaced, regions) coord ->
          if
            | S.member coord allPlaced -> (allPlaced, regions)
            | not (gridAt coord g == Just Damaged) -> (allPlaced, regions)
            | otherwise ->
                let newRegion = floodFillDamaged g coord S.empty
                 in (S.union allPlaced newRegion, newRegion : regions)
      )
      (S.empty, [])
      (gridCoords g)

repairRegion :: Grid Coord2d MainboardElem -> S.Set Coord2d -> [Grid Coord2d MainboardElem]
repairRegion g s =
  case S.minView s of
    Nothing -> [g]
    Just (nextCoord, rest) ->
      concatMap
        (\e -> repairRegion (M.insert nextCoord e g) rest)
        (repairPossibilities nextCoord g)

-- OK this approach doesn't work
-- egressCount :: Grid Coord2d MainboardElem -> S.Set Coord2d -> Int
-- egressCount g s =
--   S.fold (+) 0 $
--     S.map
--       ( \(x, y) ->
--           let up = (x, y - 1)
--               down = (x, y + 1)
--               left = (x + 1, y)
--               right = (x - 1, y)
--            in case gridAt_ (x, y) g of
--                 Vertical -> (if not (S.member up s) then 1 else 0) + (if not (S.member down s) then 1 else 0)
--                 Horizontal -> (if not (S.member left s) then 1 else 0) + (if not (S.member right s) then 1 else 0)
--                 S7Trace -> (if not (S.member left s) then 1 else 0) + (if not (S.member down s) then 1 else 0)
--                 JTrace -> (if not (S.member up s) then 1 else 0) + (if not (S.member left s) then 1 else 0)
--                 LTrace -> (if not (S.member up s) then 1 else 0) + (if not (S.member right s) then 1 else 0)
--                 FTrace -> (if not (S.member down s) then 1 else 0) + (if not (S.member right s) then 1 else 0)
--                 _ -> error "invalid"
--       )
--       s

mainboardNeighbors :: Grid Coord2d MainboardElem -> Coord2d -> [Coord2d]
mainboardNeighbors g (x, y) =
  case gridAt_ (x, y) g of
    Vertical -> [(x, y - 1), (x, y + 1)]
    Horizontal -> [(x - 1, y), (x + 1, y)]
    S7Trace -> [(x - 1, y), (x, y + 1)]
    JTrace -> [(x - 1, y), (x, y - 1)]
    LTrace -> [(x + 1, y), (x, y - 1)]
    FTrace -> [(x + 1, y), (x, y + 1)]
    e -> error ("invalid: " ++ show (x, y) ++ " " ++ show e)

hasCycle :: Grid Coord2d MainboardElem -> Coord2d -> Int -> (Bool, S.Set Coord2d)
hasCycle g coord maxWalk =
  walk (Seq.singleton (coord, Nothing, 0), S.singleton coord)
  where
    walk (Empty, visited) = (False, visited)
    walk (((node, prev, dist) :<| nextQueue), visited)
      | dist == maxWalk = walk (nextQueue, visited)
      | any (`S.member` visited) others = (True, visited)
      | otherwise =
          walk
            ( foldl'
                (\(queue', visited') next -> (queue' |> (next, Just node, dist + 1), S.insert next visited'))
                (nextQueue, visited)
                others
            )
      where
        others = filter (\c -> Just c /= prev && not (isDamaged (gridAt_ c g))) (mainboardNeighbors g node)

-- seems like this isn't working
isValidRepair :: Grid Coord2d MainboardElem -> S.Set Coord2d -> Bool
isValidRepair g s =
  let decomposeCycles unvisited =
        case (S.minView unvisited) of
          Nothing -> True
          Just (node, nextUnvisited) ->
            let (isCycle, visited) = hasCycle g node 2000
             in if isCycle
                  then
                    False
                  else
                    decomposeCycles (S.difference nextUnvisited visited)
   in decomposeCycles s

validRepairs :: Grid Coord2d MainboardElem -> S.Set Coord2d -> [Grid Coord2d MainboardElem]
validRepairs g s =
  let repairs = (repairRegion g s) in filter (\g' -> isValidRepair g' s) repairs

-- find neighbors, walk to one of them (doesn't matter)

-- we will just try to walk

part2 :: T.Text -> Int
part2 t =
  let walk node prev visited grid =
        if isDamaged (gridAt_ node grid)
          then
            let choices = fromJust $ M.lookup node possibilities
                currentRegion = floodFillDamaged grid node (S.empty)
             in ( if
                    | S.size choices == 0 -> (trace "Backtrack (impossible repair)" Nothing)
                    | otherwise ->
                        listToMaybe $
                          mapMaybe
                            ( \e ->
                                let nextGrid = (M.insert node e grid)
                                 in case (validRepairs nextGrid (trace ("attempting repair of region " ++ show currentRegion ++ " of size " ++ show (S.size currentRegion)) (S.delete node currentRegion))) of
                                      [] -> trace "there was no repair" Nothing
                                      [g] -> trace "there was a canonical repair" $ walk node prev visited g
                                      _ -> trace "there was no canonical repair" $ walk node prev visited nextGrid
                            )
                            (S.toList choices)
                )
          else
            let next = fromJust $ listToMaybe $ filter (\c -> Just c /= prev) (mainboardNeighbors grid node)
                nextVisited = S.insert node visited
             in if S.member next nextVisited
                  then
                    if S.size nextVisited == M.size visitable
                      then
                        Just grid
                      else
                        (trace ("Backtrack (visited " ++ show next ++ " before, have not visited everything yet); visited " ++ show (S.size nextVisited) ++ "/" ++ show (M.size visitable)) (Nothing))
                  else walk next (Just node) nextVisited grid
   in case walk (trace ("Starting at " ++ show start) start) Nothing S.empty finalGrid of
        Just grid -> totalPrintTime grid
        Nothing -> -1000
  where
    initialGrid =
      fst $
        ( ( dropWhile (\(_, n) -> n > 0) $
              iterate (\(g, _) -> repairGrid g) ((parseInput t), 1)
          )
            !! 0
        )
    regions = damagedRegions initialGrid
    (finalGrid, possibilities) =
      foldl'
        ( \(unrepairedGrid, possibilities') region ->
            case (validRepairs unrepairedGrid region) of
              [] -> error "should have had at least one valid repair"
              [g] -> (g, possibilities')
              -- I can narrow it down to 1.3 million possible grids, which is
              -- tractable, definitely more tractable than the current
              -- copying the grid that many times seems awful
              l ->
                let coordPossibilities =
                      S.toList $
                        S.map (\coord -> (trace (show (coord, S.fromList $ map (\g -> gridAt_ coord g) l)) (coord, S.fromList $ map (\g -> gridAt_ coord g) l))) region
                 in ( ( foldl'
                          ( \g (c, s) ->
                              if
                                | S.size s == 1 -> (M.insert c (S.findMin s) g)
                                | otherwise -> g
                          )
                          unrepairedGrid
                          coordPossibilities
                      ),
                      M.union possibilities' (M.fromList coordPossibilities)
                    )
        )
        (initialGrid, M.empty)
        regions
    visitable = (M.filter (\e -> not (e == Obstruction)) (trace (gridToString finalGrid) finalGrid))
    start = (M.keys visitable) !! 0

--       finalGrid = foldl' (\g region -> fromJust $ repairRegion g region) initialGrid (damagedRegions initialGrid)
--    in totalPrintTime (trace (gridToString finalGrid) finalGrid)

-- | part2
-- >>> part2 "..........\n.|.F..|...\n..|....-..\n...L.F-..J\nL...#...-.\n.....-...|\n..7#L..|..\n|.........\n..||..-.-.\n.........."
-- 2663193
