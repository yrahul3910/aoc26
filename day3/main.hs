import Data.Set qualified as S

countSquares grid r c =
  length
    [ ()
    | i <- [0 .. r - 1],
      j <- [0 .. c - 1],
      grid !! i !! j == '#',
      k <- [1 .. min (r - i - 1) (c - j - 1)],
      grid !! (i + k) !! j == '#',
      grid !! i !! (j + k) == '#',
      grid !! (i + k) !! (j + k) == '#'
    ]

countSquaresRotated grid r c = f `div` 4
  where
    -- Collect all coordinates into a set so lookup is fast (O(log P))
    corners = [(i, j) | i <- [0 .. r - 1], j <- [0 .. c - 1], grid !! i !! j == '#']
    set = S.fromList corners
    pairs = liftA2 (,) corners corners

    f =
      length
        [ ()
        | -- Loop over pairs of '#' points A, B and treat A -> B as a candidate side
          ((r1, c1), (r2, c2)) <- pairs,
          (r1, c1) /= (r2, c2),
          -- The edge vector is (dr, dc) = (r2 - r1, c2 - c1), so rotating by 90 degrees is (-dc, dr).
          -- Adding this to A and B gives the other two corners that must be present in the set.
          S.member (r1 + c1 - c2, c1 + r2 - r1) set,
          S.member (r2 + c1 - c2, c2 + r2 - r1) set
        ]

part1 grid =
  countSquares grid (length grid) (length $ grid !! 0)

part2 grid =
  countSquaresRotated grid (length grid) (length $ grid !! 0)

main = do
  raw <- readFile "input.txt"
  let grid = lines raw

  print $ part1 grid
  print $ part2 grid
