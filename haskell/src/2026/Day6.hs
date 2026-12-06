module Day6 where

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
import Util (Parser, isqrt, parseOrDie)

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

part2 :: T.Text -> Int
part2 _ = 1
