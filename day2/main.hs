import Data.List (elemIndex)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)

findNext w idx lst = idx + 1 + (fromMaybe 0 $ elemIndex w $ drop (idx + 1) lst)

counter arr =
  M.fromListWith (+) [(x, 1) | x <- arr]

part1 program =
  foldl' (\acc wp -> findNext wp acc (cycle "roygbv")) 0 program

part2 program =
  part1 $
    concatMap (\c -> replicate (M.findWithDefault 0 c (counter program)) c) "rvbgyo"

main = do
  raw <- readFile "input.txt"
  let program = concat (words raw)

  print (part1 program)
  print (part2 program)
