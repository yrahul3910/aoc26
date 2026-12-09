import Control.Monad (replicateM)
import Data.Char (intToDigit)
import Data.Set qualified as S
import Data.Text qualified as T
import GHC.Internal.Numeric (showInt, showOct)

toText :: Int -> T.Text
toText = T.pack . show

toOctDigits :: Int -> Int
toOctDigits 0 = 0
toOctDigits n = 10 * toOctDigits q + r
  where
    (q, r) = n `divMod` 8

appendDigit :: Int -> Int -> Int
appendDigit 0 n = n
appendDigit v n = 10 * v + n

subDigits v a b =
  read . T.unpack $ T.replace a b (toText v)

transform :: Int -> String -> Int
transform n "bksp" = n `div` 10
transform n "oct" = toOctDigits n
transform n op
  | T.isInfixOf (T.pack "->") (T.pack op) =
      let parts = T.splitOn (T.pack "->") (T.pack op)
       in subDigits n (parts !! 0) (parts !! 1)
  | (op !! 0) == '/' = let ('/' : a) = op in n `div` (read a)
  | (op !! 0) == '*' = let ('*' : a) = op in n * (read a)
  | otherwise = appendDigit n (read op)

main = do
  raw <- readFile "input.txt"
  let buttons = map (filter (`notElem` "[]")) (words raw)
  let combos = replicateM 3 buttons :: [[String]]

  let result = sum $ S.fromList $ map (foldl transform 0) combos

  print result
