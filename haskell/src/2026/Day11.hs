module Day11 where

import Data.Text qualified as T
import Text.Megaparsec (choice, optional)
import Text.Megaparsec.Char (string)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, parseOrDie)

data Modifier = LessThan Int | GreaterThan Int deriving (Show)

data Instruction = Add Int (Maybe Modifier) | Minus Int (Maybe Modifier) deriving (Show)

-- $setup
-- >>> example = "acc = acc + 48 if acc < 460\nacc = 1538 - acc\nacc = 2109 - acc if acc > 1055\nacc = acc + 513\nacc = acc + -8 if acc > 1554\nacc = 3937 - acc\nacc = 4773 - acc if acc > 2385\nacc = acc + 1 if acc > 2380\nacc = 4765 - acc if acc < 2382\nacc = acc + -1 if acc < 2384\nacc = 4769 - acc if acc < 2385\nacc = acc + -359"

modifier :: Parser (Modifier)
modifier = string " if acc " *> choice [LessThan <$ string "< ", GreaterThan <$ string "> "] <*> L.signed (pure ()) L.decimal

instruction :: Parser Instruction
instruction =
  string "acc = "
    *> choice
      [ Add <$ string "acc + " <*> L.signed (pure ()) L.decimal,
        Minus <$> L.signed (pure ()) L.decimal <* string " - acc"
      ]
    <*> optional modifier

step :: Int -> Instruction -> Int
step a (Add m (Nothing)) = a + m
step a (Add m (Just (LessThan n))) = if a < n then a + m else a
step a (Add m (Just (GreaterThan n))) = if a > n then a + m else a
step a (Minus m (Nothing)) = m - a
step a (Minus m (Just (LessThan n))) = if a < n then m - a else a
step a (Minus m (Just (GreaterThan n))) = if a > n then m - a else a

-- | parsing
-- >>> (parseOrDie instruction) <$> T.splitOn "\n" example
-- [Add 48 (Just (LessThan 460)),Minus 1538 Nothing,Minus 2109 (Just (GreaterThan 1055)),Add 513 Nothing,Add (-8) (Just (GreaterThan 1554)),Minus 3937 Nothing,Minus 4773 (Just (GreaterThan 2385)),Add 1 (Just (GreaterThan 2380)),Minus 4765 (Just (LessThan 2382)),Add (-1) (Just (LessThan 2384)),Minus 4769 (Just (LessThan 2385)),Add (-359) Nothing]
-- >>> part1 example
-- 3545
part1 :: T.Text -> Int
part1 t = foldl' step 2026 $ (parseOrDie instruction) <$> T.splitOn "\n" t

part2 :: T.Text -> Int
part2 _ = 1
