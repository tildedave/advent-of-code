{-# LANGUAGE ScopedTypeVariables #-}

module Search where

import Control.Monad.Identity (Identity (runIdentity))
import Data.Heap (MinPrioHeap)
import Data.Heap qualified as H
import Data.Map.Strict qualified as M
import Data.Maybe (fromJust)
import Data.Set qualified as S

type DijkstraState a = (Ord a) => (M.Map a Int, S.Set a, MinPrioHeap Int (Int, a))

addNextState :: (Ord a) => a -> Int -> Int -> DijkstraState a -> DijkstraState a
addNextState node hValue dist (distances, visited, queue) =
  ( M.insert node dist distances,
    visited,
    H.insert (hValue + dist, (dist, node)) queue
  )

distanceState :: (Ord a) => a -> DijkstraState a -> Maybe Int
distanceState node (distances, _, _) =
  M.lookup node distances

isVisitedState :: (Ord a) => a -> DijkstraState a -> Bool
isVisitedState node (_, visited, _) = node `S.member` visited

isNodeCloser :: (Ord a) => a -> Int -> DijkstraState a -> Bool
isNodeCloser node newDist state =
  case distanceState node state of
    Nothing -> True
    Just d' -> newDist < d'

aStarM :: forall a m. (Ord a, Monad m) => a -> (a -> m [(a, Int)]) -> (a -> m Bool) -> (a -> Int) -> (a -> m Bool) -> m (M.Map a Int, Maybe (a, Int))
aStarM start getNeighbors (isGoal :: a -> m Bool) (h :: a -> Int) (shouldPrune :: a -> m Bool) =
  loop
    ( M.singleton start (0 :: Int),
      S.empty,
      H.singleton (h start, (0, start))
    )
  where
    loop :: DijkstraState a -> m (M.Map a Int, Maybe (a, Int))
    loop (distances, visited, queue) =
      case H.view queue of
        -- apparently pure is the cool new way to write return
        Nothing -> pure (distances, Nothing)
        Just ((_, (d, next)), nextQueue) ->
          if
            | d > M.findWithDefault maxBound next distances -> loop (distances, visited, nextQueue)
            | next `S.member` visited -> loop (distances, visited, nextQueue)
            | otherwise -> do
                prune <- shouldPrune next
                if prune
                  then
                    loop (distances, visited, nextQueue)
                  else do
                    goal <- isGoal next
                    if goal
                      then
                        pure (distances, Just (next, d))
                      else do
                        neighbors <- getNeighbors next
                        loop $
                          foldr
                            ( \(neighbor, dist) state ->
                                if
                                  | isVisitedState neighbor state -> state
                                  | isNodeCloser neighbor (d + dist) state -> addNextState neighbor (h neighbor) (d + dist) state
                                  | otherwise -> state
                            )
                            (distances, S.insert next visited, nextQueue)
                            neighbors

unitDistance :: (a -> [a]) -> (a -> [(a, Int)])
unitDistance f = (\a -> [(n, 1) | n <- f a])

dijkstraSearch :: (Ord a) => a -> (a -> [a]) -> (a -> Bool) -> (a -> Bool) -> (M.Map a Int, Maybe (a, Int))
dijkstraSearch start getNeighbors isGoal shouldCutoff =
  runIdentity $ aStarM start (pure . unitDistance (getNeighbors)) (pure . isGoal) (const 0) (pure . shouldCutoff)

dijkstraSearchWithDistance :: (Ord a) => a -> (a -> [(a, Int)]) -> (a -> Bool) -> (a -> Bool) -> (M.Map a Int, Maybe (a, Int))
dijkstraSearchWithDistance start getNeighbors isGoal shouldCutoff =
  runIdentity $ aStarM start (pure . getNeighbors) (pure . isGoal) (const 0) (pure . shouldCutoff)

aStar :: (Ord a) => a -> (a -> [a]) -> (a -> Bool) -> (a -> Int) -> (a -> Bool) -> (M.Map a Int, Maybe (a, Int))
aStar start getNeighbors isGoal h shouldCutoff =
  runIdentity $ aStarM start (pure . unitDistance (getNeighbors)) (pure . isGoal) h (pure . shouldCutoff)
