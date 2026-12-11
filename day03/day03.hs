-- Run with runghc day03.hs
-- Correct answers: 415, ?
{-# OPTIONS_GHC -Wno-x-partial #-}

import Data.List (elemIndices, tails)

main :: IO ()
main = do
  input <- parseInput <$> readFile "input.txt"
  print $ solution1 input

parseInput :: String -> [(Int, Int)]
parseInput = concat . zipWith (\y -> map (,y) . elemIndices '#') [0 ..] . lines

solution1 :: [(Int, Int)] -> Int
solution1 trees = length $ filter isSquare pairs
  where
    pairs = [(a, b) | (a : bs) <- tails trees, b <- bs]
    isSquare ((x1, y1), (x2, y2)) = x2 - x1 == y2 - y1 && (x1, y2) `elem` trees && (x2, y1) `elem` trees
