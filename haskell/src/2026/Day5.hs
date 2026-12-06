module Day5 where

import Data.Functor (($>))
import Data.Maybe (fromJust)
import Data.Set qualified as S
import Data.Text qualified as T
import Text.Megaparsec (MonadParsec (try), choice)
import Text.Megaparsec.Char (char, string)
import Text.Megaparsec.Char.Lexer as L
import Util (Parser, parseOrDie, unsnoc)

data Button = AppendButton Int | MultButton Int | DivideButton Int | ReplaceButton Int Int | OctalButton | BackspaceButton deriving (Show)

button :: Parser Button
button =
  char '['
    *> choice
      [ try (ReplaceButton <$> L.decimal <* string "->" <*> L.decimal) <* char ']',
        AppendButton <$> L.decimal <* char ']',
        (char '*') *> (MultButton <$> L.decimal) <* char ']',
        (char '/') *> (DivideButton <$> L.decimal) <* char ']',
        string "oct" $> OctalButton <* char ']',
        string "bksp" $> BackspaceButton <* char ']'
      ]

numberToOctal :: (Integral a, Show a) => a -> [Char]
numberToOctal n =
  if n == 0
    then "0"
    else
      numberToOctal (n `div` 8) ++ [(show $ n `mod` 8) !! 0]

pushButton :: Button -> Int -> Int
pushButton (AppendButton n) m = m * 10 + n
pushButton (MultButton n) m = n * m
pushButton (DivideButton n) m = m `div` n
pushButton (ReplaceButton a b) m =
  let (chA, chB) = (show a !! 0, show b !! 0)
   in read $ [if ch == chA then chB else ch | ch <- show m]
pushButton (OctalButton) n = read $ numberToOctal n
pushButton (BackspaceButton) n =
  let remainder = fst $ fromJust $ unsnoc (show n)
   in if length remainder == 0 then 0 else read remainder

pushButtonPart2 :: Button -> Int -> Int
pushButtonPart2 b n =
  let result = pushButton b n
   in if length (show result) > 4
        then
          n
        else result

-- | button pushing
-- >>> pushButton (AppendButton 3) 0
-- 3
-- >>> pushButton (AppendButton 3) 3
-- 33
-- >>> pushButton (MultButton 11) 0
-- 0
-- >>> pushButton (MultButton 11) 123
-- 1353
-- >>> pushButton (DivideButton 7) 117
-- 16
-- >>> pushButton (DivideButton 7) 16
-- 2
-- >>> pushButton (ReplaceButton 1 8) 101
-- 808
-- >>> pushButton (ReplaceButton 0 8) 0
-- 8
-- >>> pushButton OctalButton 123
-- 173
-- >>> pushButton OctalButton 173
-- 255
-- >>> pushButton BackspaceButton 26
-- 2
-- >>> pushButton BackspaceButton 2
-- 0

-- | button parsing
-- >>> parseOrDie button "[5]"
-- AppendButton 5
-- >>> parseOrDie button "[1->9]"
-- ReplaceButton 1 9
-- >>> parseOrDie button "[*1]"
-- MultButton 1
-- >>> parseOrDie button "[/1]"
-- DivideButton 1
-- >>> parseOrDie button "[oct]"
-- OctalButton
-- >>> parseOrDie button "[bksp]"
-- BackspaceButton
neighbors :: [Button] -> [Int] -> [Int]
neighbors buttons nums =
  [pushButton b n | b <- buttons, n <- nums]

part1 :: T.Text -> Int
part1 t =
  let buttons = (parseOrDie button) <$> T.splitOn " " t
      sets = map S.fromList <$> take 4 $ iterate (neighbors buttons) [0]
   in sum $ S.toList $ foldl' S.union S.empty sets

-- | part1
-- >>> part1 "[9] [*9] [/2] [1->9] [oct] [bksp]"
-- 4268
neighborsPart2 :: [Button] -> [Int] -> [Int]
neighborsPart2 buttons nums =
  [pushButtonPart2 b n | b <- buttons, n <- nums]

-- actually we can go backwards.  that will be smarter.
-- let's try going forward with a DFS type approach first.

depthFirstSearch :: [Button] -> S.Set Int -> Int -> S.Set Int
depthFirstSearch buttons visited n =
  foldl'
    ( \v m ->
        if S.member m v
          then
            v
          else depthFirstSearch buttons v m
    )
    (S.insert n visited)
    [pushButtonPart2 b n | b <- buttons]

part2 :: T.Text -> Int
part2 t =
  let buttons = (parseOrDie button) <$> T.splitOn " " t
   in sum $ S.toList $ depthFirstSearch buttons (S.empty) 0

-- | part2
-- >>> part2 "[9] [*9] [/2] [1->9] [oct] [bksp]"
-- 35332647
