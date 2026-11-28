module Day19 where

import Data.Text qualified as T
import Text.Megaparsec.Char (space, string)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (Parser, add4, first4, fourth4, mult4, parseOrDie, second4, third4)

data Blueprint = Blueprint
  { id :: Int,
    oreCost :: Int,
    clayCost :: Int,
    obsidianCost :: (Int, Int), -- ore + clay
    geodeCost :: (Int, Int) -- ore + obsidian
  }
  deriving (Show)

parseBlueprint :: Parser Blueprint
parseBlueprint = do
  _id <- string "Blueprint " *> L.decimal <* ":\n" <* space
  oreCost <- string "Each ore robot costs " *> L.decimal <* " ore.\n" <* space
  clayCost <- string "Each clay robot costs " *> L.decimal <* " ore.\n" <* space
  obsidianCost <- (,) <$ string "Each obsidian robot costs " <*> L.decimal <* " ore and " <*> L.decimal <* " clay.\n" <* space
  geodeCost <- (,) <$ string "Each geode robot costs " <*> L.decimal <* " ore and " <*> L.decimal <* " obsidian." <* space

  pure (Blueprint _id oreCost clayCost obsidianCost geodeCost)

-- | parseBlueprint
-- >>> parseOrDie parseBlueprint "Blueprint 1:\n  Each ore robot costs 4 ore.\n  Each clay robot costs 2 ore.\n  Each obsidian robot costs 3 ore and 14 clay.\n  Each geode robot costs 2 ore and 7 obsidian."
-- Blueprint {id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
parseInput :: T.Text -> [Blueprint]
parseInput t = map (parseOrDie parseBlueprint) (T.splitOn "\n\n" t)

-- | parseInput
-- >>> parseInput "Blueprint 1:\n  Each ore robot costs 4 ore.\n  Each clay robot costs 2 ore.\n  Each obsidian robot costs 3 ore and 14 clay.\n  Each geode robot costs 2 ore and 7 obsidian.\n\nBlueprint 2:\n  Each ore robot costs 2 ore.\n  Each clay robot costs 3 ore.\n  Each obsidian robot costs 3 ore and 8 clay.\n  Each geode robot costs 3 ore and 12 obsidian."
-- [Blueprint {id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)},Blueprint {id = 2, oreCost = 2, clayCost = 3, obsidianCost = (3,8), geodeCost = (3,12)}]

-- OK, so this is a search problem, and we need DFS with aggressive cutoffs to solve it.
-- This was my most difficult problem when I did this in Clojure :-)

data SearchState = SearchState
  { materials :: (Int, Int, Int, Int),
    robotCount :: (Int, Int, Int, Int),
    time :: Int
  }
  deriving (Show)

tickMany :: Int -> SearchState -> SearchState
tickMany t (SearchState counts robots time) = SearchState (add4 counts (mult4 robots t)) robots (time + t)

tick :: SearchState -> SearchState
tick = tickMany 1

buildOreRobot :: Blueprint -> SearchState -> Maybe SearchState
buildOreRobot (Blueprint _ oreCost _ _ _) (SearchState counts@(ore, _, _, _) robots time) =
  if ore >= oreCost
    then
      Just $ SearchState ((first4 (\n -> n - oreCost)) (add4 counts robots)) (first4 (+ 1) robots) (time + 1)
    else
      Nothing

buildClayRobot :: Blueprint -> SearchState -> Maybe SearchState
buildClayRobot (Blueprint _ _ oreCost _ _) (SearchState counts@(ore, _, _, _) robots time) =
  if ore >= oreCost
    then
      Just $ SearchState ((first4 (\n -> n - oreCost)) (add4 counts robots)) (second4 (+ 1) robots) (time + 1)
    else
      Nothing

buildObsidianRobot :: Blueprint -> SearchState -> Maybe SearchState
buildObsidianRobot (Blueprint _ _ _ (oreCost, clayCost) _) (SearchState counts@(ore, clay, _, _) robots time) =
  if ore >= oreCost && clay >= clayCost
    then
      let mats = (second4 (\n -> n - clayCost) (first4 (\n -> n - oreCost) (add4 counts robots)))
       in Just $ SearchState mats (third4 (+ 1) robots) (time + 1)
    else Nothing

buildGeodeRobot :: Blueprint -> SearchState -> Maybe SearchState
buildGeodeRobot (Blueprint _ _ _ _ (oreCost, obsidianCost)) (SearchState counts@(ore, _, obsidian, _) robots time) =
  if ore >= oreCost && obsidian >= obsidianCost
    then
      let mats = (third4 (\n -> n - obsidianCost) (first4 (\n -> n - oreCost) (add4 counts robots)))
       in Just $ SearchState {materials = mats, robotCount = (fourth4 (+ 1) robots), time = (time + 1)}
    else Nothing

-- | buildOreRobot
-- >>> exampleBlueprint = Blueprint {id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> buildOreRobot exampleBlueprint (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 0)
-- Nothing
-- >>> buildOreRobot exampleBlueprint (SearchState (4, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just (SearchState {materials = (1,0,0,0), robotCount = (2,0,0,0), time = 1})
-- >>> buildGeodeRobot exampleBlueprint (SearchState (4, 25, 7, 2) (1, 4, 2, 1) 21)
-- Just (SearchState {materials = (3,29,2,3), robotCount = (1,4,2,2), time = 22})
-- >>> tick (SearchState (3, 29, 2, 3) (1, 4, 2, 2) 22)
-- SearchState {materials = (4,33,4,5), robotCount = (1,4,2,2), time = 23}

-- OK, now we need to transition the SearchState across multiple hops

timeToBuildOreRobot :: Blueprint -> SearchState -> Maybe Int
timeToBuildOreRobot (Blueprint _ oreCost _ _ _) (SearchState (ore, _, _, _) (oreRobots, _, _, _) _) =
  if
    | oreRobots == 0 -> Nothing
    | otherwise -> Just $ (neededOre + (oreRobots - 1) `div` oreRobots)
  where
    neededOre = max (oreCost - ore) 0

timeToBuildClayRobot :: Blueprint -> SearchState -> Maybe Int
timeToBuildClayRobot (Blueprint _ _ oreCost _ _) (SearchState (ore, _, _, _) (oreRobots, _, _, _) _) =
  if
    | oreRobots == 0 -> Nothing
    | otherwise -> Just $ (neededOre + (oreRobots - 1) `div` oreRobots)
  where
    neededOre = max (oreCost - ore) 0

timeToBuildObsidianRobot :: Blueprint -> SearchState -> Maybe Int
timeToBuildObsidianRobot (Blueprint _ _ _ (oreCost, clayCost) _) (SearchState (ore, clay, _, _) (oreRobots, clayRobots, _, _) _) =
  if
    | oreRobots == 0 -> Nothing
    | clayRobots == 0 -> Nothing
    | otherwise ->
        Just $
          max
            (neededOre + (oreRobots - 1) `div` oreRobots)
            (neededClay + (clayRobots - 1) `div` clayRobots)
  where
    neededOre = max (oreCost - ore) 0
    neededClay = max (clayCost - clay) 0

timeToBuildGeodeRobot :: Blueprint -> SearchState -> Maybe Int
timeToBuildGeodeRobot (Blueprint _ _ _ _ (oreCost, obsidianCost)) (SearchState (ore, _, obsidian, _) (oreRobots, _, obsidianRobots, _) _) =
  if
    | oreRobots == 0 -> Nothing
    | obsidianRobots == 0 -> Nothing
    | otherwise ->
        Just $
          max
            (neededOre + (oreRobots - 1) `div` oreRobots)
            (neededObsidian + (obsidianRobots - 1) `div` obsidianRobots)
  where
    neededOre = max (oreCost - ore) 0
    neededObsidian = max (obsidianCost - obsidian) 0

nextBuildOreRobot :: Blueprint -> SearchState -> Maybe SearchState
nextBuildOreRobot bp ss = timeToBuildOreRobot bp ss >>= (\t -> buildOreRobot bp (tickMany t ss))

nextBuildClayRobot :: Blueprint -> SearchState -> Maybe SearchState
nextBuildClayRobot bp ss = timeToBuildClayRobot bp ss >>= (\t -> buildClayRobot bp (tickMany t ss))

nextBuildObsidianRobot :: Blueprint -> SearchState -> Maybe SearchState
nextBuildObsidianRobot bp ss = timeToBuildObsidianRobot bp ss >>= (\t -> buildObsidianRobot bp (tickMany t ss))

nextBuildGeodeRobot :: Blueprint -> SearchState -> Maybe SearchState
nextBuildGeodeRobot bp ss = timeToBuildGeodeRobot bp ss >>= (\t -> buildGeodeRobot bp (tickMany t ss))

-- | More complex building transitions
-- >>> exampleBlueprint = Blueprint {id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> timeToBuildOreRobot exampleBlueprint (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just 4
-- >>> timeToBuildClayRobot exampleBlueprint (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just 2
-- >>> timeToBuildClayRobot exampleBlueprint (SearchState (4, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just 0
-- >>> timeToBuildClayRobot exampleBlueprint (SearchState (10, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just 0
-- >>> nextBuildClayRobot exampleBlueprint (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just (SearchState {materials = (1,0,0,0), robotCount = (1,1,0,0), time = 3})

-- timeToBuildGeodeRobot :: Blueprint -> SearchState -> Maybe Int
-- timeToBuildGeodeRobot (Blueprint _ _ _ _ (oreCost, obsidianCost)) (SearchState counts@(ore, _, obsidian, _) (oreRobots, _, obsidianRobots, _) _) =
