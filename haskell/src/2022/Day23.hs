module Day23 where

import Data.List (unfoldr)
import Data.Map qualified as M
import Data.Maybe (fromJust, isJust, mapMaybe)
import Data.Set qualified as S
import Data.Text qualified as T
import Util (Coord2d, add2, parseGrid)

parseElfCoords :: T.Text -> S.Set Coord2d
parseElfCoords t =
  S.fromList $ M.keys $ M.filter (== '#') $ parseGrid id t

surroundingCoords :: Coord2d -> S.Set Coord2d
surroundingCoords (x, y) = S.fromList $ [(x + dx, y + dy) | dx <- [-1 .. 1], dy <- [-1 .. 1], not ((dx == 0) && (dy == 0))]

north :: Coord2d -> S.Set Coord2d
north (x, y) = S.fromList [(x - 1, y - 1), (x, y - 1), (x + 1, y - 1)]

south :: Coord2d -> S.Set Coord2d
south (x, y) = S.fromList [(x + 1, y + 1), (x, y + 1), (x + 1, y + 1)]

east :: Coord2d -> S.Set Coord2d
east (x, y) = S.fromList [(x + 1, y - 1), (x + 1, y), (x + 1, y + 1)]

west :: Coord2d -> S.Set Coord2d
west (x, y) = S.fromList [(x - 1, y - 1), (x - 1, y), (x - 1, y + 1)]

proposeStep :: S.Set Coord2d -> Coord2d -> Maybe Coord2d
proposeStep elfPositions coord =
  if
    | S.disjoint (surroundingCoords coord) elfPositions -> Nothing
    | S.disjoint (north coord) elfPositions -> Just $ add2 coord (0, -1)
    | S.disjoint (south coord) elfPositions -> Just $ add2 coord (0, 1)
    | S.disjoint (east coord) elfPositions -> Just $ add2 coord (-1, 0)
    | S.disjoint (west coord) elfPositions -> Just $ add2 coord (1, 0)
    | otherwise -> Nothing

-- \| otherwise -> error ("impossible " ++ show elfPositions ++ show coord ++ show (surroundingCoords coord) ++ show (north coord))

nextPositions :: S.Set Coord2d -> Maybe (S.Set Coord2d)
nextPositions elfPositions =
  let steps = S.map (\coord -> (coord, proposeStep elfPositions coord)) elfPositions
      confirmedMoves =
        S.fromList $
          M.keys $
            M.filter (== 1) $
              M.fromListWith (+) $
                mapMaybe (\(_, opt) -> (\c -> (c, 1 :: Int)) <$> opt) (S.toList steps)
      (finalStationary, finalMoved) =
        S.foldr
          ( \(coord, opt) (stationaryElves, movedElves) ->
              case opt of
                Nothing -> (S.insert coord stationaryElves, movedElves)
                Just move -> if S.member move confirmedMoves then (stationaryElves, S.insert coord movedElves) else (S.insert coord stationaryElves, movedElves)
          )
          (S.empty, S.empty)
          steps
   in if null finalMoved
        then
          Nothing
        else Just (S.union finalMoved finalStationary)

boundingRect :: S.Set Coord2d -> ((Int, Int), (Int, Int))
boundingRect coords =
  ((minimum xCoords, minimum yCoords), (maximum xCoords, maximum yCoords))
  where
    coordList = S.toList coords
    xCoords = fst <$> coordList
    yCoords = snd <$> coordList

emptyGround :: S.Set Coord2d -> Int
emptyGround coords =
  length $ [(x, y) | x <- [xmin .. xmax], y <- [ymin .. ymax], not $ S.member (x, y) coords]
  where
    ((xmin, ymin), (xmax, ymax)) = boundingRect coords

--    in S.fold (\(coord, nextPosition) (stationaryElves, movedElves) ->

--    ))

part1 :: T.Text -> Int
part1 t =
  emptyGround $ unfoldr (\p -> fmap (\x -> (x, x)) (nextPositions p)) (parseElfCoords t) !! 10

part2 :: T.Text -> Int
part2 _ = 1
