module Day19 where

import Data.Text qualified as T
import Text.Megaparsec.Char (space, string)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (Parser, parseOrDie)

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
data SearchState = SearchState
  { materials :: (Int, Int, Int, Int),
    robotCount :: (Int, Int, Int, Int)
  }

parseInput :: T.Text -> [Blueprint]
parseInput t = map (parseOrDie parseBlueprint) (T.splitOn "\n\n" t)

-- | parseInput
-- >>> parseInput "Blueprint 1:\n  Each ore robot costs 4 ore.\n  Each clay robot costs 2 ore.\n  Each obsidian robot costs 3 ore and 14 clay.\n  Each geode robot costs 2 ore and 7 obsidian.\n\nBlueprint 2:\n  Each ore robot costs 2 ore.\n  Each clay robot costs 3 ore.\n  Each obsidian robot costs 3 ore and 8 clay.\n  Each geode robot costs 3 ore and 12 obsidian."
-- [Blueprint {id = 1, oreCost = 4, clayCost = 2, obsidianCost = (3,14), geodeCost = (2,7)},Blueprint {id = 2, oreCost = 2, clayCost = 3, obsidianCost = (3,8), geodeCost = (3,12)}]
