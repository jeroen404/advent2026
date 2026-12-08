module Day01 (part1, part2) where

import qualified Data.Map as Map
import Data.List (sortOn)
import Data.Ord (Down(..))

-- https://adventofcode.com/2026/day/1


tally :: [String] -> Map.Map String Int
tally xs = Map.fromListWith (+) [(x, 1) | x <- xs]

sortedTally :: Ord b => Map.Map String Int -> ((String, Int) -> b) -> [(String, Int)]
sortedTally m sortFn = sortOn (sortFn) (Map.toList m)

solve :: Ord b => ((String, Int) -> b) -> String -> Int
solve sortFn input = product ( map (read . fst) (take 3 (sortedTally  (tally (lines input)) sortFn)))


part1 :: String -> String
part1 input = show (solve (Down . snd) input)

part2 :: String -> String
part2 input = show (solve snd input)
