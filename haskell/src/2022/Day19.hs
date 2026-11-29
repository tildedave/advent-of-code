module Day19 where

import Data.Map qualified as M
import Data.Maybe (catMaybes, fromJust, isJust)
import Data.Text qualified as T
import Debug.Trace (trace)
import Text.Megaparsec.Char (space, string)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (Parser, add4, divUpper, first4, fourth4, fth4, mult4, parseOrDie, second4, sub4, third4)

data Blueprint = Blueprint
  { _id :: Int,
    oreCost :: Int,
    clayCost :: Int,
    obsidianCost :: (Int, Int), -- ore + clay
    geodeCost :: (Int, Int) -- ore + obsidian
  }
  deriving (Show)

parseBlueprint :: Parser Blueprint
parseBlueprint = do
  _id <- string "Blueprint " *> L.decimal <* ":" <* space
  oreCost <- string "Each ore robot costs " *> L.decimal <* " ore." <* space
  clayCost <- string "Each clay robot costs " *> L.decimal <* " ore." <* space
  obsidianCost <- (,) <$ string "Each obsidian robot costs " <*> L.decimal <* " ore and " <*> L.decimal <* " clay." <* space
  geodeCost <- (,) <$ string "Each geode robot costs " <*> L.decimal <* " ore and " <*> L.decimal <* " obsidian." <* space

  pure (Blueprint _id oreCost clayCost obsidianCost geodeCost)

-- | parseBlueprint
-- >>> parseOrDie parseBlueprint "Blueprint 1:\n  Each ore robot costs 4 ore.\n  Each clay robot costs 2 ore.\n  Each obsidian robot costs 3 ore and 14 clay.\n  Each geode robot costs 2 ore and 7 obsidian."
-- Blueprint {_id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
parseInput :: T.Text -> [Blueprint]
parseInput t = map (parseOrDie parseBlueprint) (T.splitOn "\n\n" t)

-- | parseInput
-- >>> parseInput "Blueprint 1:\n  Each ore robot costs 4 ore.\n  Each clay robot costs 2 ore.\n  Each obsidian robot costs 3 ore and 14 clay.\n  Each geode robot costs 2 ore and 7 obsidian.\n\nBlueprint 2:\n  Each ore robot costs 2 ore.\n  Each clay robot costs 3 ore.\n  Each obsidian robot costs 3 ore and 8 clay.\n  Each geode robot costs 3 ore and 12 obsidian."
-- [Blueprint {_id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)},Blueprint {_id = 2, oreCost = 2, clayCost = 3, obsidianCost = (3,8), geodeCost = (3,12)}]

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
  if canBuildGeodeRobot bp state
    then
      let mats = (third4 (\n -> n - obsidianCost) (first4 (\n -> n - oreCost) (add4 counts robots)))
       in pruneByEndTime $ SearchState {materials = mats, robotCount = (fourth4 (+ 1) robots), time = (time - 1)}
    else Nothing

-- | buildOreRobot
-- >>> exampleBlueprint = Blueprint {_id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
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
    | otherwise -> Just $ neededOre `divUpper` oreRobots
  where
    neededOre = max (oreCost - ore) 0

timeToBuildClayRobot :: Blueprint -> SearchState -> Maybe Int
timeToBuildClayRobot (Blueprint _ _ oreCost _ _) (SearchState (ore, _, _, _) (oreRobots, _, _, _) _) =
  if
    | oreRobots == 0 -> Nothing
    | otherwise -> Just $ neededOre `divUpper` oreRobots
  where
    neededOre = max (oreCost - ore) 0

timeToBuildObsidianRobot :: Blueprint -> SearchState -> Maybe Int
timeToBuildObsidianRobot (Blueprint _ _ _ (oreCost, clayCost) _) (SearchState (ore, clay, _, _) (oreRobots, clayRobots, _, _) _) =
  if
    | oreRobots == 0 -> Nothing
    | clayRobots == 0 -> Nothing
    | otherwise ->
        Just $
          max (neededOre `divUpper` oreRobots) (neededClay `divUpper` clayRobots)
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
            (neededOre `divUpper` oreRobots)
            (neededObsidian `divUpper` obsidianRobots)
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

standPat :: SearchState -> SearchState
standPat ss = fromJust $ tickMany ss (time ss)

--    in final {materials = add4 (materials final) (robotCount final)}

-- | Transition examples from problem description (Blueprint 1)
-- >>> exampleBlueprint = Blueprint {_id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> timeToBuildOreRobot exampleBlueprint (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just 4
-- >>> timeToBuildClayRobot exampleBlueprint (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just 2
-- >>> timeToBuildClayRobot exampleBlueprint (SearchState (4, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just 0
-- >>> timeToBuildClayRobot exampleBlueprint (SearchState (10, 0, 0, 0) (1, 0, 0, 0) 0)
-- Just 0
-- >>> nextBuildClayRobot exampleBlueprint (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 24)
-- Just (SearchState {materials = (1,0,0,0), robotCount = (1,1,0,0), time = 21})
-- >>> nextBuildClayRobot exampleBlueprint (SearchState (1, 0, 0, 0) (1, 1, 0, 0) 21)
-- Just (SearchState {materials = (1,2,0,0), robotCount = (1,2,0,0), time = 19})
-- >>> nextBuildClayRobot exampleBlueprint (SearchState (1, 2, 0, 0) (1, 2, 0, 0) 19)
-- Just (SearchState {materials = (1,6,0,0), robotCount = (1,3,0,0), time = 17})
-- >>> nextBuildObsidianRobot exampleBlueprint (SearchState (1,6,0,0) (1,3,0,0) 17)
-- Just (SearchState {materials = (2,4,0,0), robotCount = (1,3,1,0), time = 13})
-- >>> nextBuildClayRobot exampleBlueprint (SearchState (2,4,0,0) (1,3,1,0) 13)
-- Just (SearchState {materials = (1,7,1,0), robotCount = (1,4,1,0), time = 12})
-- >>> nextBuildObsidianRobot exampleBlueprint (SearchState (1,7,1,0) (1,4,1,0) 12)
-- Just (SearchState {materials = (1,5,4,0), robotCount = (1,4,2,0), time = 9})
-- >>> nextBuildGeodeRobot exampleBlueprint (SearchState (1,5,4,0) (1,4,2,0) 9)
-- Just (SearchState {materials = (2,17,3,0), robotCount = (1,4,2,1), time = 6})
-- >>> nextBuildGeodeRobot exampleBlueprint (SearchState (2,17,3,0) (1,4,2,1) 6)
-- Just (SearchState {materials = (3,29,2,3), robotCount = (1,4,2,2), time = 3})
-- >>> standPat (SearchState (3,29,2,3) (1,4,2,2) 3)
-- SearchState {materials = (6,41,8,9), robotCount = (1,4,2,2), time = 0}
startState :: Int -> SearchState
startState endTime = SearchState {materials = (0, 0, 0, 0), robotCount = (1, 0, 0, 0), time = endTime}

-- finalGeodes :: SearchState -> Int
-- finalGeodes ss =
--     ss { materials = add4 (materials final) (robotCount final) }
--   fth4 $ add4 (materials final) (robotCount final)
--   where
--     final = standPat ss

previousResources :: SearchState -> SearchState
previousResources (SearchState counts robots time) =
  -- robots and time aren't accurate
  SearchState (sub4 counts robots) robots (time + 1)

-- | previousResources
-- >>> previousResources (SearchState {materials = (1,2,0,0), robotCount = (1,2,0,0), time = 25})
-- SearchState {materials = (0,0,0,0), robotCount = (1,2,0,0), time = 26}
couldHaveBuiltOreRobot :: Blueprint -> SearchState -> Bool
couldHaveBuiltOreRobot bp ss = canBuildOreRobot bp (previousResources ss)

couldHaveBuiltClayRobot :: Blueprint -> SearchState -> Bool
couldHaveBuiltClayRobot bp ss = canBuildClayRobot bp (previousResources ss)

couldHaveBuiltObsidianRobot :: Blueprint -> SearchState -> Bool
couldHaveBuiltObsidianRobot bp ss = canBuildObsidianRobot bp (previousResources ss)

couldHaveBuiltGeodeRobot :: Blueprint -> SearchState -> Bool
couldHaveBuiltGeodeRobot bp ss = canBuildGeodeRobot bp (previousResources ss)

-- | invalidateIfTrue
-- >>> bp = Blueprint {_id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> ss = SearchState (4, 15, 0, 0) (1, 3, 0, 0) 14
-- >>> canBuildOreRobot bp ss
-- True

-- | standPat
-- >>> bp = Blueprint {_id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> standPat (SearchState (3, 29, 2, 3) (1, 4, 2, 2) 3)
-- SearchState {materials = (6,41,8,9), robotCount = (1,4,2,2), time = 0}
nextStates :: Blueprint -> SearchState -> [SearchState]
nextStates bp ss =
  if
    | isJust buildGeode -> [fromJust $ buildGeode]
    | otherwise ->
        -- clay and obsidian are both needed.
        -- I imagine invalidating the geode build isn't important
        -- note here: invalidation is invalidating a potentially fast-forwarded state
        catMaybes
          [ if couldHaveBuiltGeodeRobot bp ss then Nothing else nextBuildGeodeRobot bp ss,
            if couldHaveBuiltObsidianRobot bp ss then Nothing else nextBuildObsidianRobot bp ss,
            if couldHaveBuiltClayRobot bp ss then Nothing else nextBuildClayRobot bp ss,
            if couldHaveBuiltOreRobot bp ss then Nothing else nextBuildOreRobot bp ss,
            if (time ss) == 0 then Nothing else Just $ standPat ss
          ]
  where
    buildGeode = buildGeodeRobot bp ss

-- | nextStates
-- >>> bp = Blueprint {_id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> nextStates bp (standPat (SearchState (3, 29, 2, 3) (1, 4, 2, 2) 2))
-- []
-- >>> nextStates bp (SearchState (0, 0, 0, 0) (1, 0, 0, 0) 24)
-- [SearchState {materials = (1,0,0,0), robotCount = (1,1,0,0), time = 21},SearchState {materials = (1,0,0,0), robotCount = (2,0,0,0), time = 19},SearchState {materials = (24,0,0,0), robotCount = (1,0,0,0), time = 0}]

-- OK now we write a DFS with a cutoff algo.  I can't remember what I ended up
-- doing for my Clojure solution but this was the hardest by far of the year IIRC.
-- Ideas from https://old.reddit.com/r/adventofcode/comments/zujwgo/2022_day_19_part_1_i_am_at_a_complete_standstill/
-- If you could afford to build a robot in one minute but chose to not build it, it'll never be better to build it the next minute, either.
-- Always build geode robot in any state that can build it (right?)
-- You can also maintain a list of maximum geode count by time, and discard any state that has fewer geodes at the given step than the maximum so far.

-- keeping track of visited states doesn't matter
-- depthFirstSearch state bestGeodesByTime =

maxGeodes :: Int -> Blueprint -> Int
maxGeodes endTime bp =
  let dfs bestSeenSoFar state =
        let numGeodeRobots = (fth4 (robotCount state))
            numGeodes = (fth4 (materials state))
            t = (time state)
            upperBound = numGeodes + numGeodeRobots * t + t * (t - 1) `div` 2
            final = standPat state
            (shouldCutoff, nextBestSeenSoFar) =
              if
                | upperBound < bestSeenSoFar -> (True, bestSeenSoFar)
                | otherwise ->
                    (False, max bestSeenSoFar (fth4 (materials final)))
         in if shouldCutoff
              then
                nextBestSeenSoFar
              else
                foldl'
                  dfs
                  nextBestSeenSoFar
                  (nextStates bp state)
   in dfs 0 (startState endTime)

-- | maxGeodes
-- >>> bp = Blueprint {_id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)}
-- >>> maxGeodes 24 bp
-- 9
-- >>> bp2 = Blueprint {_id = 2, oreCost = 2, clayCost = 3, obsidianCost = (3,8), geodeCost = (3,12)}
-- >>> maxGeodes 24 bp2
-- 12

-- These run too slowly to run as part of the doctests, but they do pass.
-- maxGeodes 32 bp
-- 56
-- maxGeodes 32 bp2
-- 62
qualityLevel :: Blueprint -> Int
qualityLevel bp = _id bp * maxGeodes 24 bp

part1 :: T.Text -> Int
part1 t =
  sum $ map (qualityLevel . parseOrDie parseBlueprint) (T.splitOn "\n" t)

part2 :: T.Text -> Int
part2 t =
  product $ map (maxGeodes 32 . parseOrDie parseBlueprint) (take 3 (T.splitOn "\n" t))
