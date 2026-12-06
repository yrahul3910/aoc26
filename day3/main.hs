countSquares grid i j n
  | grid !! i !! j /= '#' = 0
  | otherwise = sum $ map (\arr -> fromEnum $ all (\(x, y) -> grid !! x !! y == '#') arr) [[(i + k, j), (i, j + k), (i + k, j + k)] | k <- [1 .. min (n - i - 1) (n - j - 1)]]

main = do
  raw <- readFile "small.txt"
  let grid = lines raw

  let n = length grid
  let count = sum $ map (\i -> sum $ map (\j -> countSquares grid i j n) [0 .. n - 1]) [0 .. n - 1]

  print count
