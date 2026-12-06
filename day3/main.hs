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

part1 grid =
  countSquares grid (length grid) (length $ grid !! 0)

main = do
  raw <- readFile "input.txt"
  let grid = lines raw

  print $ part1 grid
