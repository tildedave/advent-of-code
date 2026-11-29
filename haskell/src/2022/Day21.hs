module Day21 where

import Data.Map qualified as M
import Data.Maybe (fromJust)
import Data.Text qualified as T
import Text.Megaparsec (choice, count, (<|>))
import Text.Megaparsec.Char (lowerChar, string)
import Text.Megaparsec.Char.Lexer qualified as L
import Util (Parser, parseOrDie)

type Label = T.Text

data Expr
  = NumExpr Int
  | MinusExpr Label Label
  | AddExpr Label Label
  | MultExpr Label Label
  | DivExpr Label Label
  deriving (Show)

label :: Parser Label
label = T.pack <$> count 4 lowerChar

operator :: Parser (Label -> Label -> Expr)
operator =
  choice
    [ MultExpr <$ (string " * "),
      MinusExpr <$ (string " - "),
      AddExpr <$ (string " + "),
      DivExpr <$ (string " / ")
    ]

expr :: Parser Expr
expr = (NumExpr <$> L.decimal) <|> ((\lhs op rhs -> op lhs rhs) <$> label <*> operator <*> label)

line :: Parser (Label, Expr)
line = (,) <$> label <* string ": " <*> expr

-- | line
-- >>> parseOrDie expr "pppw + sjmn"
-- AddExpr "pppw" "sjmn"
-- >>> parseOrDie expr "32"
-- NumExpr 32
-- >>> parseOrDie line "root: pppw + sjmn"
-- ("root",AddExpr "pppw" "sjmn")
parseInput :: T.Text -> M.Map Label Expr
parseInput t =
  foldl' (\b (a, e) -> M.insert a e b) (M.empty) $ (parseOrDie line <$> T.splitOn "\n" t)

monkeySolve :: M.Map Label Expr -> T.Text -> Int
monkeySolve m l =
  case fromJust $ M.lookup l m of
    NumExpr n -> n
    AddExpr l1 l2 -> monkeySolve m l1 + monkeySolve m l2
    MultExpr l1 l2 -> monkeySolve m l1 * monkeySolve m l2
    MinusExpr l1 l2 -> monkeySolve m l1 - monkeySolve m l2
    DivExpr l1 l2 -> monkeySolve m l1 `div` monkeySolve m l2

part1 :: T.Text -> Int
part1 t = monkeySolve (parseInput t) "root"

-- | part1
-- >>> part1 "root: pppw + sjmn\ndbpl: 5\ncczh: sllz + lgvd\nzczc: 2\nptdq: humn - dvpt\ndvpt: 3\nlfqf: 4\nhumn: 5\nljgn: 2\nsjmn: drzm * dbpl\nsllz: 4\npppw: cczh / lfqf\nlgvd: ljgn * ptdq\ndrzm: hmdt - zczc\nhmdt: 32"
-- 152
part2 :: T.Text -> Int
part2 _ = 1
