module Day25 where

import Data.Text qualified as T

digitToSnafu :: Int -> Char
digitToSnafu 0 = '0'
digitToSnafu (-2) = '='
digitToSnafu (-1) = '-'
digitToSnafu (1) = '1'
digitToSnafu (2) = '2'
digitToSnafu _ = error "invalid argument"

snafuToDigit :: Char -> Int
snafuToDigit '0' = 0
snafuToDigit '=' = -2
snafuToDigit '-' = -1
snafuToDigit '1' = 1
snafuToDigit '2' = 2
snafuToDigit _ = error "invalid argument"

decimalToSnafu :: Int -> String
decimalToSnafu x =
  let walk n l =
        if
          | n == 0 -> ('0' : l)
          | d >= 3 -> walk ((n + 5 - d) `div` 5) ((digitToSnafu (d - 5)) : l)
          | otherwise -> walk ((n - d) `div` 5) (digitToSnafu d : l)
        where
          d = n `mod` 5
   in dropWhile (== '0') $ walk x []

snafuToDecimal :: String -> Int
snafuToDecimal s =
  foldl' (\acc (n, d) -> acc + snafuToDigit d * (5 ^ n)) 0 (zip [length s - 1, length s - 2 .. 0] s)

-- | decimalToSnafu
-- >>> decimalToSnafu 3
-- "1="
-- >>> decimalToSnafu 314159265
-- "1121-1110-1=0"
-- >>> decimalToSnafu 12345
-- "1-0---0"

-- | snafuToDecimal
-- >>> snafuToDecimal "1="
-- 3
-- >>> snafuToDecimal "1121-1110-1=0"
-- 314159265
part1 :: T.Text -> String
part1 t =
  decimalToSnafu $ sum $ snafuToDecimal <$> T.unpack <$> T.splitOn "\n" t

-- | part1
-- >>> part1 "1=-0-2\n12111\n2=0=\n21\n2=01\n111\n20012\n112\n1=-1=\n1-12\n12\n1=\n122"
-- "2=-1=0"
