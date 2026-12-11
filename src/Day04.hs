{-# OPTIONS_GHC -Wno-x-partial #-}
module Day04 (part1, part2) where

-- https://adventofcode.com/2026/day/4

import qualified Data.Set as Set
import qualified Data.Map as Map

distinctChars :: String -> [Char]
distinctChars str = Set.toList (Set.fromList str) -- '?' is already skipped in lengthWorks

-- quick pre-filter: every letter must fit the letter n positions further
quickCheck :: String -> Int -> Bool
quickCheck pattern n = and (zipWith (\a b -> a == b || a == '?' || b == '?') pattern (drop n pattern))

-- | Can an instruction of length n, repeated, produce this pattern?
-- Letter i of the instruction comes back at positions i, i+n, i+2n, ... (so: j `mod` n == i).
-- All non-'?' letters at those positions must therefore be the same.
--
-- Step 1: give every letter its position with zip [0..], skip '?' characters
-- Step 2: give letters their position modulo n (group number)
-- Step 3: merge groups with the same position modulo n
-- Step 4: check that each group has at most one distinct character

lengthWorks :: String -> Int -> Bool
lengthWorks pattern n = all (\g -> length (distinctChars g) <= 1) groups   -- check that each group has at most one distinct character
    where
      pairs  = [ (mod j n, [c]) | (j, c) <- zip [0..] pattern, c /= '?' ]   -- (group number, [character])
      groups = Map.elems (Map.fromListWith (++) pairs)                      -- merge letters per group

shortestInstructionLength :: String -> Int
shortestInstructionLength pattern = head [ n | n <- [1..], quickCheck pattern n, lengthWorks pattern n ]

part1 :: String -> String
part1 input = show (sum $ map shortestInstructionLength (lines input)) 

part2 :: String -> String
part2 input = show (shortestInstructionLength (filter (/= '\n') input))
