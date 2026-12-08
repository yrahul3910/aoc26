import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Set qualified as S

-- | Take every `n`th element from a list.
takeStep :: Int -> [a] -> [a]
takeStep _ [] = []
takeStep n (x : xs) = x : takeStep n (drop (n - 1) xs)

-- | Check if the given list contains at most one distinct non-'?' character.
atMostOneDistinctFixed :: [Char] -> Bool
atMostOneDistinctFixed arr =
  length (S.delete '?' $ S.fromList arr) < 2

-- | Solver for the puzzle.
--
-- Finds the minimum valid period `k`, where `1 <= k <= length s`. A period `k` is valid iff each slice
-- `s[r::k]` (for 0 <= r < k) contains at most one distinct non-? character.
solve :: [Char] -> Int
solve s = fromMaybe (length s) (find valid [1 .. length s])
  where
    valid k = all (\r -> atMostOneDistinctFixed $ takeStep k (drop r s)) [0 .. k - 1]

part1 :: String -> Int
part1 = sum . map solve . lines

part2 :: String -> Int
part2 = solve . concat . lines

main = do
  raw <- readFile "input.txt"

  print $ part1 raw
  print $ part2 raw
