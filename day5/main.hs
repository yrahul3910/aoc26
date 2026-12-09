import Control.Monad (replicateM)
import Data.Char (intToDigit)
import Data.Sequence qualified as Q
import Data.Set qualified as S
import Data.Text qualified as T
import Numeric (showInt, showOct)

-- | Convert an integer to a `Text`.
toText :: Int -> T.Text
toText = T.pack . show

-- | Convert the number to octal, then read that representation in base 10.
--
-- ## Example
--
-- > toOctDigits 12   -- returns 14
toOctDigits :: Int -> Int
toOctDigits 0 = 0
toOctDigits n = 10 * toOctDigits q + r
  where
    (q, r) = n `divMod` 8

-- | Append a digit to the end of a number.
--
-- Assumes the second argument `n` (the digit) is positive and under 10. Regardless, this
-- function returns 10 * v + n.
appendDigit :: Int -> Int -> Int
appendDigit 0 n = n
appendDigit v n = 10 * v + n

-- | Replace all occurrences of one substring with another in a number's decimal representation.
subDigits :: (Read c) => Int -> T.Text -> T.Text -> c
subDigits v a b =
  read . T.unpack $ T.replace a b (toText v)

-- | Transform a value according to the puzzle's rules.
transform :: Int -> String -> Int
transform n "bksp" = n `div` 10
transform n "oct" = toOctDigits n
transform n ('/' : a) = n `div` (read a)
transform n ('*' : a) = n * read a
transform n op
  | T.isInfixOf (T.pack "->") (T.pack op) =
      let parts = T.splitOn (T.pack "->") (T.pack op)
       in subDigits n (parts !! 0) (parts !! 1)
  | otherwise = appendDigit n (read op)

part1 :: [String] -> Int
part1 buttons = sum $ S.fromList $ map (foldl transform 0) combos
  where
    combos = replicateM 3 buttons :: [[String]]

solvePart2 :: [String] -> S.Set Int -> [Int] -> (S.Set Int, S.Set Int)
solvePart2 _ seen [] = (seen, S.empty)
solvePart2 buttons seen q =
  solvePart2 buttons (S.union seen unseen) (S.toList unseen)
  where
    transformed = S.fromList $ filter (< 10000) $ map transform q <*> buttons :: S.Set Int
    unseen = S.filter (< 10000) $ S.difference transformed seen

part2 buttons = sum $ fst $ solvePart2 buttons S.empty [0]

main = do
  raw <- readFile "input.txt"
  let buttons = map (filter (`notElem` "[]")) (words raw) :: [String]

  print $ part1 buttons
  print $ part2 buttons
