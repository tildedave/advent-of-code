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
  = NumExpr Rational
  | MinusExpr Label Label
  | AddExpr Label Label
  | MultExpr Label Label
  | DivExpr Label Label
  deriving (Show)

label :: Parser Label
label = T.pack <$> count 4 lowerChar

operator :: Parser (T.Text -> T.Text -> Expr)
operator =
  choice
    [ MultExpr <$ (string " * "),
      MinusExpr <$ (string " - "),
      AddExpr <$ (string " + "),
      DivExpr <$ (string " / ")
    ]

expr :: Parser Expr
expr = (NumExpr <$> L.decimal) <|> ((\lhs op rhs -> op lhs rhs) <$> (label) <*> operator <*> (label))

line :: Parser (Label, Expr)
line = (,) <$> label <* string ": " <*> expr

-- | line
-- >>> parseOrDie expr "pppw + sjmn"
-- AddExpr "pppw" "sjmn"
-- >>> parseOrDie expr "32"
-- NumExpr (32 % 1)
-- >>> parseOrDie line "root: pppw + sjmn"
-- ("root",AddExpr "pppw" "sjmn")
parseInput :: T.Text -> M.Map Label Expr
parseInput t =
  foldl' (\b (a, e) -> M.insert a e b) (M.empty) $ (parseOrDie line <$> T.splitOn "\n" t)

monkeySolve :: M.Map Label Expr -> T.Text -> Rational
monkeySolve m l =
  case fromJust $ M.lookup l m of
    NumExpr n -> n
    AddExpr l1 l2 -> monkeySolve m l1 + monkeySolve m l2
    MultExpr l1 l2 -> monkeySolve m l1 * monkeySolve m l2
    MinusExpr l1 l2 -> monkeySolve m l1 - monkeySolve m l2
    DivExpr l1 l2 -> monkeySolve m l1 / monkeySolve m l2

part1 :: T.Text -> Int
part1 t = truncate $ monkeySolve (parseInput t) "root"

-- | part1
-- >>> part1 "root: pppw + sjmn\ndbpl: 5\ncczh: sllz + lgvd\nzczc: 2\nptdq: humn - dvpt\ndvpt: 3\nlfqf: 4\nhumn: 5\nljgn: 2\nsjmn: drzm * dbpl\nsllz: 4\npppw: cczh / lfqf\nlgvd: ljgn * ptdq\ndrzm: hmdt - zczc\nhmdt: 32"
-- 152

-- It looks like I just manually solved this for my Clojure solution.
-- Symbolic execution is another approach that might be fun to try.
-- OK instead of symbolic execution we will do it a different way:
-- solve for humn, force equality from left to right, then evaluate the
-- side that we fully can (via an updated version of monkeySolve)

hasHuman :: M.Map Label Expr -> T.Text -> Bool
hasHuman m l =
  if l == "humn"
    then True
    else case fromJust $ M.lookup l m of
      NumExpr _ -> False
      AddExpr l1 l2 -> hasHuman m l1 || hasHuman m l2
      MultExpr l1 l2 -> hasHuman m l1 || hasHuman m l2
      MinusExpr l1 l2 -> hasHuman m l1 || hasHuman m l2
      DivExpr l1 l2 -> hasHuman m l1 || hasHuman m l2

evaluatePartTwo :: M.Map Label Expr -> T.Text -> Rational
evaluatePartTwo m l =
  if l == "humn"
    then
      error "cannot evaluate human label"
    else case fromJust $ M.lookup l m of
      NumExpr n -> n
      AddExpr l1 l2 -> evaluatePartTwo m l1 + evaluatePartTwo m l2
      MultExpr l1 l2 -> evaluatePartTwo m l1 * evaluatePartTwo m l2
      MinusExpr l1 l2 -> evaluatePartTwo m l1 - evaluatePartTwo m l2
      DivExpr l1 l2 -> evaluatePartTwo m l1 / evaluatePartTwo m l2

solvePartTwo :: M.Map Label Expr -> T.Text -> Rational -> Rational
solvePartTwo m l target =
  if l == "humn"
    then target
    else case fromJust $ M.lookup l m of
      (NumExpr _) -> error "numExpr cannot contain humn"
      (AddExpr l1 l2) ->
        if
          | hasHuman m l1 -> solvePartTwo m l1 (target - evaluatePartTwo m l2)
          | hasHuman m l2 -> solvePartTwo m l2 (target - evaluatePartTwo m l1)
          | otherwise -> error "one of the branches must have the human"
      (MultExpr l1 l2) ->
        if
          | hasHuman m l1 -> solvePartTwo m l1 (target / evaluatePartTwo m l2)
          | hasHuman m l2 -> solvePartTwo m l2 (target / evaluatePartTwo m l1)
          | otherwise -> error "one of the branches must have the human"
      (MinusExpr l1 l2) ->
        if
          | hasHuman m l1 -> solvePartTwo m l1 (target + evaluatePartTwo m l2)
          | hasHuman m l2 -> solvePartTwo m l2 (evaluatePartTwo m l1 - target)
          | otherwise -> error "one of the branches must have the human"
      (DivExpr l1 l2) ->
        if
          | hasHuman m l1 -> solvePartTwo m l1 (target * evaluatePartTwo m l2)
          | hasHuman m l2 -> solvePartTwo m l2 (evaluatePartTwo m l1 / target)
          | otherwise -> error "one of the branches must have the human"

part2 :: T.Text -> Int
part2 t =
  let m = (parseInput t)
   in truncate $ case (fromJust $ M.lookup "root" m) of
        AddExpr left right ->
          ( if
              | hasHuman m left -> solvePartTwo m left (evaluatePartTwo m right)
              | hasHuman m right -> solvePartTwo m right (evaluatePartTwo m left)
              | otherwise -> error "one of the branches must have the human"
          )
        _ -> error "must have been an add expr"

-- >>> part2 "root: pppw + sjmn\ndbpl: 5\ncczh: sllz + lgvd\nzczc: 2\nptdq: humn - dvpt\ndvpt: 3\nlfqf: 4\nhumn: 5\nljgn: 2\nsjmn: drzm * dbpl\nsllz: 4\npppw: cczh / lfqf\nlgvd: ljgn * ptdq\ndrzm: hmdt - zczc\nhmdt: 32"
-- 301
