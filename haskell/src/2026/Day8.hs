module Day8 where

import Data.List (uncons)
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Text.Megaparsec (many)
import Text.Megaparsec.Char (lowerChar, space, string)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (Parser, parseOrDie)

substring :: Int -> Int -> String -> String
substring n l = take l . drop (n - 1)

-- we will start naively and assume it does not work for part2
step :: Int -> String -> String
step n s =
  let next = reverse $ substring (n - 1) n s
   in s ++ next

-- | step
-- >>> step 1 "abcde"
-- "abcdea"
-- >>> step 2 "abcdea"
-- "abcdeacb"
parseInput :: Parser (String, Int, Int)
parseInput = do
  seed <- string "Seed: " *> many lowerChar <* space
  start <- string "Password start: " *> L.decimal <* space
  l <- string "Password length: " *> L.decimal <* space
  pure $ (seed, start, l)

-- | parseInput
-- >>> parseOrDie parseInput "Seed: abcde\nPassword start: 60\nPassword length: 8"
-- ("abcde",60,8)
part1 :: T.Text -> String
part1 t =
  let (seed, start, len) = parseOrDie parseInput t
   in substring start len $
        snd $
          fst $
            fromJust $
              uncons $
                dropWhile (\(_, s) -> length s < (start + len)) $
                  iterate (\(n, s) -> (n + 1, step n s)) (0, seed)

-- | part1
-- >>> part1 "Seed: abcde\nPassword start: 60\nPassword length: 8"
-- "dceacbed"
part2 :: T.Text -> T.Text
part2 _ = "banana"
