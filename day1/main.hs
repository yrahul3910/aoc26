import Data.List (sort, sortBy, sortOn)
import Data.Map.Strict qualified as M
import Data.Maybe (mapMaybe)
import Data.Ord (Down (Down))
import Text.Read (readMaybe)

-- | Count occurrences of each element in a list.
--
-- Uses a strict map under the hood.
counter arr =
  {-
  M.insertWith f key newValue map

  \* If key is missing: inserts (key, newValue).
  \* If key is already there with oldValue: replaces it with (key, f newValue oldValue).

  So `M.insertWith (+) el 1 acc` uses `+` as the binary operator with 1 and `oldValue`, which is what we need

  ```hs
  foldl' (\acc el -> M.insertWith (+) el 1 acc) M.empty arr
  ```

  The below is shorthand:
  -}
  M.toList $ M.fromListWith (+) [(x, 1) | x <- arr]

solver sortFn = do
  contents <- readFile "input.txt"

  let nums = (mapMaybe readMaybe . lines) contents :: [Int]
  let counts = sortFn $ counter nums
  let sortedByCount = take 3 $ map fst counts

  let result = foldl' (*) 1 sortedByCount :: Int
  print result

part1 = solver $ sortOn (Down . snd)

part2 = solver $ sortOn snd

main = do
  pure part1 ()
  pure part2 ()
