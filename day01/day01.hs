-- Run with runghc day01.hs
-- Correct answers: 43117448, 9623400

import Data.List (sort, sortOn)
import Data.List.NonEmpty qualified as NE

main :: IO ()
main = do
  input <- readFile "input.txt"
  print $ solution1 input
  print $ solution2 input

solution1 :: String -> Integer
solution1 = product . take 3 . reverse . idsSortedByCount

solution2 :: String -> Integer
solution2 = product . take 3 . idsSortedByCount

idsSortedByCount :: String -> [Integer]
idsSortedByCount = map NE.head . sortOn length . NE.group . sort . map read . lines
