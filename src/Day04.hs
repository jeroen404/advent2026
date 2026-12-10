{-# OPTIONS_GHC -Wno-x-partial #-}
module Day04 (part1, part2) where

-- https://adventofcode.com/2026/day/4
import qualified Data.Set as Set
import Control.Monad (replicateM)

 -- test if the instructions match the pattern, allowing '?' as a wildcard
instructionsMatch :: String -> String -> Bool
instructionsMatch [] [] = True
instructionsMatch (ins1 : otherins) (pat1 : otherpat) = (pat1 == ins1 || pat1 == '?') && instructionsMatch otherins otherpat
instructionsMatch _ _ = False

distinctChars :: String -> [Char]
distinctChars str = Set.toList (Set.fromList (filter (/= '?') str))

shortestInstructionLength :: String -> Int
shortestInstructionLength pattern = 
    if null dc then 1 else head [ n | n <- [1..], any matches (replicateM n dc) ]
    where
        dc = distinctChars pattern
        matches canditate = instructionsMatch (take (length pattern) (cycle canditate)) pattern

part1 :: String -> String
part1 input = show (sum $ map shortestInstructionLength (lines input)) 

part2 :: String -> String
part2 input = show (shortestInstructionLength (filter (/= '\n') input))
