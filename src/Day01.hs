module Day01 (part1, part2) where

-- https://adventofcode.com/2026/day/1

import qualified Data.Map as Map
import Data.List (sortOn)
import Data.Ord (Down(..))

type TallyMap = Map.Map String Int
type Tally = (String, Int)

tally :: [String] -> TallyMap
tally xs = Map.fromListWith (+) [(x, 1) | x <- xs]

sortedTally :: Ord b => TallyMap -> (Tally -> b) -> [Tally]
sortedTally m sortFn = sortOn (sortFn) (Map.toList m)

solve :: Ord b => (Tally -> b) -> String -> Int
solve sortFn input = product ( map (read . fst) (take 3 (sortedTally (tally (lines input)) sortFn)))


part1 :: String -> String
part1 input = show (solve (Down . snd) input)

part2 :: String -> String
part2 input = show (solve snd input)
