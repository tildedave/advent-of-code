module Day6 where

import Data.List (uncons)
import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Set qualified as S
import Data.Text qualified as T
import Debug.Trace (traceShow)
import Graph (AdjacencyMatrix, adjacencyToInitialWeights, allPairsShortestPaths)
import Search (dijkstraSearch)
import Text.Megaparsec (optional, some)
import Text.Megaparsec.Char (char)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, isqrt, manhattanDistance, parseOrDie)

connector :: Parser (Int, [Int])
connector = do
  n <- L.decimal
  _ <- char '-'
  a <- L.decimal
  al <- optional (some ((char ',') *> L.decimal))
  pure $
    ( n,
      case al of
        Nothing -> [a]
        Just l -> a : l
    )

-- | parsing connectors
-- >>> parseOrDie connector "6-9"
-- (6,[9])
-- >>> parseOrDie connector "6-9,8"
-- (6,[9,8])
-- >>> parseOrDie connector "5-7,6,2"
-- (5,[7,6,2])
parseAdjacencyMatrix :: T.Text -> AdjacencyMatrix Int
parseAdjacencyMatrix t =
  --   foldl'
  --     ( \m (x, dest') ->
  --         foldl'
  --           ( \m' dest ->
  --               M.alter
  --                 ( \case
  --                     Nothing -> Just [dest]
  --                     Just l -> Just (dest : l)
  --                 )
  --                 x
  --                 m'
  --           )
  --           m
  --           dest'
  --     )
  --     M.empty
  M.fromListWith (++) $
    concatMap (\(x, dest) -> [(x, [d]) | d <- dest] ++ [(d, [x]) | d <- dest]) $
      parseOrDie connector <$> T.splitOn "\n" t

part1 :: T.Text -> Int
part1 t =
  let adj = (parseAdjacencyMatrix t)
      maxDistance = isqrt (length $ adj)
      helper candidates =
        let current = S.findMin candidates
            distanceMap = fst $ dijkstraSearch current (\n -> fromJust $ M.lookup n adj) (const False) (const False)
            tooFar = M.filter (>= maxDistance) distanceMap
         in if length tooFar == 0
              then
                current
              else
                helper (S.difference candidates (S.fromList (current : (M.keys tooFar))))
   in helper (S.fromList (M.keys adj))

--     ( filter
--       (\x ->
--         let distanceMap, _ = dijkstraSearch x (\n -> fromJust $ M.lookup n adj)
--         (const False) (const False)
--         in
--             all (y)
--       [x | x <- M.keys adj]
--   ))
--     !! 0

-- >>> part1 "7-8\n6-9,8\n1-4,6\n5-7,6,2\n9-2,4\n3-1\n8-3"
-- 6

-- it seems that the one in the center has max distance n
-- well, if we know the center, we know everything else, mostly
-- my puzzle input has distance (1,23),(2,24),(3,27)
-- also fixing the items around the center determines everything else, right?
-- ghci > [(x, y) | x <- [0 .. 80], y <- [0 .. 80], manhattanDistance (47, 30) (x, y) == 23, manhattanDistance (29, 59) (x, y) == 24, manhattanDistance (56, 35) (x, y) == 27]
-- [(29, 35), (30, 36), (31, 37), (32, 38), (33, 39), (34, 40), (35, 41), (36, 42), (37, 43), (38, 44), (39, 45), (40, 46), (41, 47), (42, 48), (43, 49), (44, 50), (45, 51), (46, 52), (47, 53)]
-- so this does not completely determine the position (80 was arbitrary, my grid is 41 x 41, but there's no reason to believe the grid is 1 indexed)

-- ghci> M.filter (== 1) $ fst $ Search.dijkstraSearch 1 (\n -> fromJust $ M.lookup n adj) (const False) (const False)
-- fromList [(1080, 1), (1144, 1), (1608, 1), (1652, 1)]
-- ghci > M.lookup 1080 (fst $ Search.dijkstraSearch 2 (\n -> fromJust $ M.lookup n adj) (const False) (const False))
-- Just 46
-- ghci > M.lookup 1080 (fst $ Search.dijkstraSearch 3 (\n -> fromJust $ M.lookup n adj) (const False) (const False))
-- Just 13
-- ghci > [(x, y) | x <- [0 .. 120], y <- [0 .. 120], manhattanDistance (47, 30) (x, y) == 1, manhattanDistance (29, 59) (x, y) == 46, manhattanDistance (56, 35) (x, y) == 13]
-- [(47, 31)]
-- OK so the frontier approach can work

part2 :: T.Text -> String
part2 t =
  let adj = (parseAdjacencyMatrix t)
      distancesFrom n = fst $ dijkstraSearch n (fromJust . (flip M.lookup adj)) (const False) (const False)
      oneDistances = distancesFrom 1
      twoDistances = distancesFrom 2
      threeDistances = distancesFrom 3
      initialPlacements = M.fromList [(1 :: Int, (47 :: Int, 30 :: Int)), (2, (29, 59)), (3, (56, 35))]
      initialPlacementDistances = M.fromList [(1 :: Int, oneDistances), (2, twoDistances), (3, threeDistances)]
      step (placements, placementDistances) =
        foldl'
          ( \(placements', placementDistances') v ->
              if M.member v placements'
                then
                  (placements', placementDistances')
                else
                  let possibilities =
                        filter
                          ( \(x, y) ->
                              all (\p -> manhattanDistance (fromJust $ (M.lookup p placements')) (x, y) == fromJust (M.lookup v (fromJust $ (M.lookup p placementDistances')))) (M.keys placements)
                          )
                          [(x, y) | x <- [0 .. 120], y <- [0 .. 120]]
                   in if length possibilities == 1
                        then
                          ( M.insert v (possibilities !! 0) placements',
                            M.insert v (distancesFrom v) placementDistances'
                          )
                        else (placements', placementDistances')
          )
          (placements, placementDistances)
          (M.keys adj)
   in (\(x, y) -> show x ++ [','] ++ show y) $
        fromJust $
          M.lookup 2026 $
            fst $
              ( dropWhile
                  (not . (\x -> M.member 2026 (fst x)))
                  $ iterate step (initialPlacements, initialPlacementDistances)
              )
                !! 0

--    in [(x, y) | x <- [0 .. 120], y <- [0 .. 120], manhattanDistance (47, 30) (x, y) == 10, manhattanDistance (29, 59) (x, y) == 53, manhattanDistance (56, 35) (x, y) == 4] (M.keys adj)
