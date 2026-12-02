-- Run with runghc day02.hs
-- Correct answers: 3865, ?
{-# OPTIONS_GHC -Wno-x-partial #-}

import Data.Char (isSpace)
import Data.List (dropWhileEnd, group, sort)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)

main :: IO ()
main = do
  input <- dropWhileEnd isSpace <$> readFile "input.txt"
  print $ solution1 'r' input
  print $ solution2 input

solution1 :: Char -> String -> Int
solution1 _ [] = 0
solution1 pos (next : program) = distance + solution1 next program
  where
    distance = 1 + length (takeWhile (/= next) (tail waypoints))
    waypoints = dropWhile (/= pos) (cycle "roygbv")

solution2 :: String -> Int
solution2 = fromMaybe undefined . Map.lookup 'r' . counts
  where
    counts :: String -> Map Char Int
    counts = Map.fromList . map (\x -> (head x, length x)) . group . sort
