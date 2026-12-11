-- Run with runghc day02.hs
-- Correct answers: 3865, 6271
{-# OPTIONS_GHC -Wno-x-partial #-}

import Data.Char (isSpace)
import Data.List (dropWhileEnd)
import Data.MultiSet (MultiSet)
import Data.MultiSet qualified as MultiSet

main :: IO ()
main = do
  input <- dropWhileEnd isSpace <$> readFile "input.txt"
  print $ solution1 'r' input
  print $ solution2 input

pattern :: String
pattern = "roygbv"

solution1 :: Char -> String -> Int
solution1 _ [] = 0
solution1 pos (next : program) = distance + solution1 next program
  where
    distance = 1 + length (takeWhile (/= next) (tail waypoints))
    waypoints = dropWhile (/= pos) (cycle pattern)

solution2 :: String -> Int
solution2 = solution1 'r' . rearrange 'r' . MultiSet.fromList
  where
    rearrange pos bagOfWaypoints
      | null bagOfWaypoints = ""
      | otherwise =
          let nextStep = head $ filter (flip MultiSet.member bagOfWaypoints) $ dropWhile (/= pos) $ cycle $ reverse pattern
           in nextStep : rearrange nextStep (MultiSet.delete nextStep bagOfWaypoints)
