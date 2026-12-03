import Data.List (elemIndex)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)

-- | Given a list `lst`, starting from index `idx`, find the index of the next `w`.
findNext w idx lst = idx + 1 + (fromMaybe 0 $ elemIndex w $ drop (idx + 1) lst)

-- | Count occurrences of each element in a list.
counter arr =
  M.fromListWith (+) [(x, 1) | x <- arr]

-- | Given a sequence of "waypoints" `program`, find the distance traveled by the puzzle's train when running on this
-- sequence, over the string "roygbv".
part1 program =
  foldl' (\acc wp -> findNext wp acc (cycle "roygbv")) 0 program

-- | Given a sequence of "waypoints" `program`, find the longest distance the puzzle's train can travel using an
-- optimal reordering of the waypoints.
--
-- The algorithm uses the rearrangement "rvbgyo" and repeats each character as often as the original program had it.
-- This rearranged program guarantees the longest distance traveled by the train.
part2 program =
  part1 $
    concatMap (\c -> replicate (M.findWithDefault 0 c (counter program)) c) "rvbgyo"

main = do
  raw <- readFile "input.txt"
  let program = concat (words raw)

  print (part1 program)
  print (part2 program)
