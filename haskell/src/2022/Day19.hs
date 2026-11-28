module Day19 where

import Data.Graph (buildG)
import Data.Map qualified as M
import Data.Maybe (catMaybes, fromJust, isJust)
import Data.Text qualified as T
import Text.Megaparsec.Char (space, string)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (Parser, add4, first4, fourth4, fth4, mult4, parseOrDie, second4, sub4, third4)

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

pruneByEndTime :: SearchState -> Maybe SearchState
pruneByEndTime ss@(SearchState _ _ time) = if time < 0 then Nothing else Just ss

tickMany :: SearchState -> Int -> Maybe SearchState
tickMany (SearchState counts robots time) t =
  pruneByEndTime $
    SearchState (add4 counts (mult4 robots t)) robots (time - t)

tick :: SearchState -> Maybe SearchState
tick = (flip tickMany) 1

canBuildOreRobot :: Blueprint -> SearchState -> Bool
canBuildOreRobot (Blueprint _ oreCost _ _ _) (SearchState (ore, _, _, _) _ _) = ore >= oreCost

buildOreRobot :: Blueprint -> SearchState -> Maybe SearchState
buildOreRobot bp@(Blueprint _ oreCost _ _ _) state@(SearchState counts robots time) =
  if canBuildOreRobot bp state
    then
      let mats = ((first4 (\n -> n - oreCost)) (add4 counts robots))
       in pruneByEndTime $ SearchState mats (first4 (+ 1) robots) (time - 1)
    else
      Nothing

canBuildClayRobot :: Blueprint -> SearchState -> Bool
canBuildClayRobot (Blueprint _ _ oreCost _ _) (SearchState (ore, _, _, _) _ _) = ore >= oreCost

buildClayRobot :: Blueprint -> SearchState -> Maybe SearchState
buildClayRobot bp@(Blueprint _ _ oreCost _ _) state@(SearchState counts robots time) =
  if canBuildClayRobot bp state
    then
      let mats = ((first4 (\n -> n - oreCost)) (add4 counts robots))
       in pruneByEndTime $ SearchState mats (second4 (+ 1) robots) (time - 1)
    else
      Nothing

canBuildObsidianRobot :: Blueprint -> SearchState -> Bool
canBuildObsidianRobot (Blueprint _ _ _ (oreCost, clayCost) _) (SearchState (ore, clay, _, _) _ _) = ore >= oreCost && clay >= clayCost

buildObsidianRobot :: Blueprint -> SearchState -> Maybe SearchState
buildObsidianRobot bp@(Blueprint _ _ _ (oreCost, clayCost) _) state@(SearchState counts robots time) =
  if canBuildObsidianRobot bp state
    then
      let mats = (second4 (\n -> n - clayCost) (first4 (\n -> n - oreCost) (add4 counts robots)))
       in pruneByEndTime $ SearchState mats (third4 (+ 1) robots) (time - 1)
    else Nothing

canBuildGeodeRobot :: Blueprint -> SearchState -> Bool
canBuildGeodeRobot (Blueprint _ _ _ _ (oreCost, obsidianCost)) (SearchState (ore, _, obsidian, _) _ _) = ore >= oreCost && obsidian >= obsidianCost

buildGeodeRobot :: Blueprint -> SearchState -> Maybe SearchState
buildGeodeRobot bp@(Blueprint _ _ _ _ (oreCost, obsidianCost)) state@(SearchState counts robots time) =
  if canBuildObsidianRobot bp state
    then
      let mats = (third4 (\n -> n - obsidianCost) (first4 (\n -> n - oreCost) (add4 counts robots)))
       in pruneByEndTime $ SearchState {materials = mats, robotCount = (fourth4 (+ 1) robots), time = (time - 1)}
    else Nothing

-- | buildOreRobot
-- >>> exampleBlueprint = Blueprint {id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> buildOreRobot exampleBlueprint (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 30)
-- Nothing
-- >>> buildOreRobot exampleBlueprint (SearchState (4, 0, 0, 0) (1, 0, 0, 0) 30)
-- Just (SearchState {materials = (1,0,0,0), robotCount = (2,0,0,0), time = 29})
-- >>> buildGeodeRobot exampleBlueprint (SearchState (4, 25, 7, 2) (1, 4, 2, 1) 9)
-- Just (SearchState {materials = (3,29,2,3), robotCount = (1,4,2,2), time = 8})
-- >>> tick (SearchState (3, 29, 2, 3) (1, 4, 2, 2) 8)
-- Just (SearchState {materials = (4,33,4,5), robotCount = (1,4,2,2), time = 7})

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
nextBuildOreRobot bp ss = timeToBuildOreRobot bp ss >>= (tickMany ss) >>= buildOreRobot bp

nextBuildClayRobot :: Blueprint -> SearchState -> Maybe SearchState
nextBuildClayRobot bp ss = timeToBuildClayRobot bp ss >>= (tickMany ss) >>= buildClayRobot bp

nextBuildObsidianRobot :: Blueprint -> SearchState -> Maybe SearchState
nextBuildObsidianRobot bp ss = timeToBuildObsidianRobot bp ss >>= (tickMany ss) >>= buildObsidianRobot bp

nextBuildGeodeRobot :: Blueprint -> SearchState -> Maybe SearchState
nextBuildGeodeRobot bp ss = timeToBuildGeodeRobot bp ss >>= (tickMany ss) >>= buildGeodeRobot bp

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
-- >>> nextBuildClayRobot exampleBlueprint (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 30)
-- Just (SearchState {materials = (1,0,0,0), robotCount = (1,1,0,0), time = 27})
-- >>> nextBuildClayRobot exampleBlueprint (SearchState (1, 0, 0, 0) (1, 1, 0, 0) 27)
-- Just (SearchState {materials = (1,2,0,0), robotCount = (1,2,0,0), time = 25})
-- >>> nextBuildClayRobot exampleBlueprint (SearchState (1, 2, 0, 0) (1, 2, 0, 0) 25)
-- Just (SearchState {materials = (1,6,0,0), robotCount = (1,3,0,0), time = 23})
startState :: Int -> SearchState
startState endTime = SearchState {materials = (0, 0, 0, 0), robotCount = (1, 0, 0, 0), time = endTime}

standPat :: SearchState -> SearchState
standPat ss = fromJust $ tickMany ss (time ss)

finalGeodes :: SearchState -> Int
finalGeodes ss =
  fth4 $ add4 (materials final) (robotCount final)
  where
    final = standPat ss

previousResources :: SearchState -> SearchState
previousResources (SearchState counts robots time) =
  -- robots and time aren't accurate
  SearchState (sub4 counts robots) robots (time + 1)

-- | previousResources
-- >>> previousResources (SearchState {materials = (1,2,0,0), robotCount = (1,2,0,0), time = 25})
-- SearchState {materials = (0,0,0,0), robotCount = (1,2,0,0), time = 26}
invalidateIfTrue :: (SearchState -> Bool) -> SearchState -> Maybe SearchState
invalidateIfTrue f ss = if f ss then Just ss else Nothing

-- | invalidateIfTrue
-- >>> bp = Blueprint {id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> ss = SearchState (4, 15, 0, 0) (1, 3, 0, 0) 14
-- >>> (nextBuildOreRobot bp ss) >>= (invalidateIfTrue (canBuildOreRobot bp))
-- Nothing

-- | standPat
-- >>> exampleBlueprint = Blueprint {id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> finalGeodes (SearchState (3, 29, 2, 3) (1, 4, 2, 2) 2)
-- 9
nextStates :: Blueprint -> SearchState -> [SearchState]
nextStates bp ss =
  if
    | isJust buildGeode -> [fromJust $ buildGeode]
    | otherwise ->
        -- clay and obsidian are both needed.
        -- I imagine invalidating the geode build isn't important
        -- note here: invalidation is invalidating a potentially fast-forwarded state
        catMaybes
          [ nextBuildGeodeRobot bp ss >>= invalidateIfTrue (canBuildGeodeRobot bp),
            nextBuildObsidianRobot bp ss >>= invalidateIfTrue (canBuildObsidianRobot bp),
            nextBuildClayRobot bp ss >>= invalidateIfTrue (canBuildClayRobot bp),
            nextBuildOreRobot bp ss >>= invalidateIfTrue (canBuildOreRobot bp)
          ]
  where
    buildGeode = buildGeodeRobot bp ss

-- OK now we write a DFS with a cutoff algo.  I can't remember what I ended up
-- doing for my Clojure solution but this was the hardest by far of the year IIRC.
-- Ideas from https://old.reddit.com/r/adventofcode/comments/zujwgo/2022_day_19_part_1_i_am_at_a_complete_standstill/
-- If you could afford to build a robot in one minute but chose to not build it, it'll never be better to build it the next minute, either.
-- Always build geode robot in any state that can build it (right?)
-- You can also maintain a list of maximum geode count by time, and discard any state that has fewer geodes at the given step than the maximum so far.

-- keeping track of visited states doesn't matter
-- depthFirstSearch state bestGeodesByTime =
