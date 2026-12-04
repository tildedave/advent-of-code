module Day2 where

import Data.Text qualified as T
import Text.Megaparsec (choice)
import Text.Megaparsec.Char (string)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, parseOrDie)

data Instruction = Forward Int | Down Int | Up Int

instruction :: Parser Instruction
instruction =
  choice
    [ (Forward <$ string "forward "),
      (Down <$ string "down "),
      (Up <$ string "up ")
    ]
    <*> L.decimal

-- | part1
-- >>> part1 "forward 5\ndown 5\nforward 8\nup 3\ndown 8\nforward 2"
-- 150
part1 :: T.Text -> Int
part1 t =
  uncurry (*)
    $ foldl'
      ( \(pos, depth) instr ->
          case instr of
            Forward n -> (pos + n, depth)
            Down n -> (pos, depth + n)
            Up n -> (pos, depth - n)
      )
      (0, 0)
    $ parseOrDie instruction <$> T.splitOn "\n" t

part2 :: T.Text -> Int
part2 t =
  (\(pos, depth, _) -> pos * depth)
    $ foldl'
      ( \(pos, depth, aim) instr ->
          case instr of
            Forward n -> (pos + n, depth + aim * n, aim)
            Down n -> (pos, depth, aim + n)
            Up n -> (pos, depth, aim - n)
      )
      (0, 0, 0)
    $ parseOrDie instruction <$> T.splitOn "\n" t

-- | part2
-- >>> part2 "forward 5\ndown 5\nforward 8\nup 3\ndown 8\nforward 2"
-- 900
