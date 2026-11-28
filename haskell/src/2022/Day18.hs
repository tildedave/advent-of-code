module Day18 where

import Data.Foldable qualified as M
import Data.List (tails)
import Data.Map qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Void (Void)
import Search (dijkstraSearch)
import Text.Megaparsec (Parsec)
import Text.Megaparsec.Byte (string)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (allSame, allUnique, fst3, parseOrDie, snd3, thd3)

-- (1,1,1) (the point) has faces
-- for dx = 0, 1, dy = 0, 1, dz = 0, 1

type Point3d = (Int, Int, Int)

vertices :: Point3d -> [Point3d]
vertices (x, y, z) = [(x + dx, y + dy, z + dz) | dx <- [0 .. 1], dy <- [0 .. 1], dz <- [0 .. 1]]

-- distinct :: (Equal a) => [a] -> Bool
-- distinct

inSamePlane :: [Point3d] -> Bool
inSamePlane pl = allUnique pl && (allSame (map fst3 pl) || allSame (map snd3 pl) || allSame (map thd3 pl))

-- | inSamePlace
-- >>> inSamePlane [(1,1,2),(2,1,2),(2,2,2),(1,2,2)]
-- True
-- >>> inSamePlane [(1,1,3),(2,1,2),(2,2,2),(1,2,2)]
-- False
faces :: Point3d -> [(Point3d, Point3d, Point3d, Point3d)]
faces pt =
  [ (p1, p2, p3, p4)
  | (p1 : r1) <- tails vl,
    (p2 : r2) <- tails r1,
    (p3 : r3) <- tails r2,
    p4 <- r3,
    inSamePlane [p1, p2, p3, p4]
  ]
  where
    vl = vertices pt

type Parser = Parsec Void T.Text

parsePoint :: Parser (Point3d)
parsePoint = (,,) <$> L.decimal <* string "," <*> L.decimal <* string "," <*> L.decimal

exposedFaces :: [Point3d] -> [(Point3d, Point3d, Point3d, Point3d)]
exposedFaces pl =
  let allFaces = concatMap faces pl
      faceCount = M.fromListWith (+) [(f, 1 :: Integer) | f <- allFaces]
   in M.keys $ M.filter (== 1) faceCount

-- | Faces
-- >>> length (faces (1,1,1))
-- 6
part1 :: T.Text -> Int
part1 t = M.length $ exposedFaces $ parseOrDie parsePoint <$> T.splitOn "\n" t

-- | part1
-- >>> part1 "2,2,2\n1,2,2\n3,2,2\n2,1,2\n2,3,2\n2,2,1\n2,2,3\n2,2,4\n2,2,6\n1,2,5\n3,2,5\n2,1,5\n2,3,5"
-- 64

-- I did flood fill / bfs for part2 in Clojure, I suppose that is fine here too.
-- can just use dijkstra as BFS

type Bounds = ((Int, Int), (Int, Int), (Int, Int))

boundingRect :: [Point3d] -> Bounds
boundingRect pl =
  -- seems best to start outside the bounds
  ((minimum px - 1, maximum px + 1), (minimum py - 1, maximum py + 1), (minimum pz - 1, maximum pz + 1))
  where
    px = fst3 <$> pl
    py = snd3 <$> pl
    pz = thd3 <$> pl

inBounds :: Bounds -> Point3d -> Bool
inBounds ((xmin, xmax), (ymin, ymax), (zmin, zmax)) (x, y, z) =
  xmin <= x && x <= xmax && ymin <= y && y <= ymax && zmin <= z && z <= zmax

add3 :: Point3d -> (Int, Int, Int) -> Point3d
add3 (x, y, z) (dx, dy, dz) = (x + dx, y + dy, z + dz)

data ProblemConfig = ProblemConfig
  { bounds :: Bounds,
    cubes :: S.Set Point3d
  }

neighbors :: ProblemConfig -> Point3d -> [Point3d]
neighbors (ProblemConfig bnds cubes) pt =
  [ pt'
  | delta <- [(-1, 0, 0), (1, 0, 0), (0, -1, 0), (0, 1, 0), (0, 0, -1), (0, 0, 1)],
    let pt' = add3 pt delta,
    inBounds bnds pt',
    not $ S.member pt' cubes
  ]

startingPoint :: Bounds -> Point3d
startingPoint ((xmin, _), (ymin, _), (zmin, _)) = (xmin, ymin, zmin)

-- this is simpler: just count the exposed faces from the outside that also match
-- the exposed faces for all the cubes
part2 :: T.Text -> Int
part2 t =
  let pts = (parseOrDie parsePoint) <$> (T.splitOn "\n" t)
      bnds = boundingRect pts
      config = ProblemConfig {bounds = bnds, cubes = S.fromList pts}
      (final, _) = dijkstraSearch (startingPoint bnds) (neighbors config) (const False) (const False)
   in S.size $ S.intersection (S.fromList (exposedFaces pts)) (S.fromList (exposedFaces (M.keys final)))

-- | part2
-- >>> part2 "2,2,2\n1,2,2\n3,2,2\n2,1,2\n2,3,2\n2,2,1\n2,2,3\n2,2,4\n2,2,6\n1,2,5\n3,2,5\n2,1,5\n2,3,5"
-- 58
