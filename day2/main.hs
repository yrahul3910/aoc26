import Data.List (elemIndex)
import Data.Maybe (fromMaybe)

findNext w idx lst = idx + 1 + (fromMaybe 0 $ elemIndex w $ drop (idx + 1) lst)

main = do
  let waypoints = cycle "roygbv" :: [Char]

  raw <- readFile "input.txt"
  let program = concat (words raw)
  let result = foldl' (\acc wp -> findNext wp acc waypoints) 0 program :: Int

  print result
