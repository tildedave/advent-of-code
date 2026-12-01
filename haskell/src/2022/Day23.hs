module Day23 where

import Data.List (unfoldr)
import Data.Map qualified as M
import Data.Maybe (mapMaybe)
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
south (x, y) = S.fromList [(x - 1, y + 1), (x, y + 1), (x + 1, y + 1)]

east :: Coord2d -> S.Set Coord2d
east (x, y) = S.fromList [(x + 1, y - 1), (x + 1, y), (x + 1, y + 1)]

west :: Coord2d -> S.Set Coord2d
west (x, y) = S.fromList [(x - 1, y - 1), (x - 1, y), (x - 1, y + 1)]

proposeStep :: (Int, S.Set Coord2d) -> Coord2d -> Maybe Coord2d
proposeStep (roundNum, elfPositions) coord =
  if
    | S.disjoint (surroundingCoords coord) elfPositions -> Nothing
    | roundNum `mod` 4 == 0 ->
        if
          | S.disjoint (north coord) elfPositions -> Just $ add2 coord (0, -1)
          | S.disjoint (south coord) elfPositions -> Just $ add2 coord (0, 1)
          | S.disjoint (west coord) elfPositions -> Just $ add2 coord (-1, 0)
          | S.disjoint (east coord) elfPositions -> Just $ add2 coord (1, 0)
          | otherwise -> Nothing
    | roundNum `mod` 4 == 1 ->
        if
          | S.disjoint (south coord) elfPositions -> Just $ add2 coord (0, 1)
          | S.disjoint (west coord) elfPositions -> Just $ add2 coord (-1, 0)
          | S.disjoint (east coord) elfPositions -> Just $ add2 coord (1, 0)
          | S.disjoint (north coord) elfPositions -> Just $ add2 coord (0, -1)
          | otherwise -> Nothing
    | roundNum `mod` 4 == 2 ->
        if
          | S.disjoint (west coord) elfPositions -> Just $ add2 coord (-1, 0)
          | S.disjoint (east coord) elfPositions -> Just $ add2 coord (1, 0)
          | S.disjoint (north coord) elfPositions -> Just $ add2 coord (0, -1)
          | S.disjoint (south coord) elfPositions -> Just $ add2 coord (0, 1)
          | otherwise -> Nothing
    | roundNum `mod` 4 == 3 ->
        if
          | S.disjoint (east coord) elfPositions -> Just $ add2 coord (1, 0)
          | S.disjoint (north coord) elfPositions -> Just $ add2 coord (0, -1)
          | S.disjoint (south coord) elfPositions -> Just $ add2 coord (0, 1)
          | S.disjoint (west coord) elfPositions -> Just $ add2 coord (-1, 0)
          | otherwise -> Nothing
    | otherwise -> error "impossible"

-- \| otherwise -> error ("impossible " ++ show elfPositions ++ show coord ++ show (surroundingCoords coord) ++ show (north coord))

showElves :: S.Set Coord2d -> T.Text
showElves coords =
  T.concat [T.pack ([if S.member (x, y) coords then '#' else '.' | x <- [xmin .. xmax]] ++ ['\n']) | y <- [ymin .. ymax]]
  where
    ((xmin, ymin), (xmax, ymax)) = boundingRect coords

nextPositions :: (Int, S.Set Coord2d) -> Maybe (Int, S.Set Coord2d)
nextPositions (roundNum, elfPositions) =
  let steps = S.map (\coord -> (coord, proposeStep (roundNum, elfPositions) coord)) elfPositions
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
                Just move ->
                  if S.member move confirmedMoves
                    then
                      (stationaryElves, S.insert move movedElves)
                    else (S.insert coord stationaryElves, movedElves)
          )
          (S.empty, S.empty)
          steps
   in if null finalMoved
        then
          Nothing
        else Just (roundNum + 1, (S.union finalMoved finalStationary))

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

elfSequence :: T.Text -> [(Int, S.Set Coord2d)]
elfSequence t = ((0, initialCoords) : unfoldr (\p -> fmap (\x -> (x, x)) (nextPositions p)) (0, initialCoords))
  where
    initialCoords = parseElfCoords t

part1 :: T.Text -> Int
part1 t =
  emptyGround . snd $ elfSequence t !! 10

part2 :: T.Text -> Int
part2 t = length $ elfSequence t

-- | part1 and part2
-- >>> let example = "....#..\n..###.#\n#...#.#\n.#...##\n#.###..\n##.#.##\n.#..#.."
-- >>> part1 example
-- 110
-- >>> part2 example
-- 20
