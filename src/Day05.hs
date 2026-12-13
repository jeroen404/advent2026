{-# OPTIONS_GHC -Wno-x-partial #-}
module Day05 (part1, part2) where

-- https://adventofcode.com/2026/day/5

import Data.Char (intToDigit)
import Data.List.Split (splitOn)
import qualified Data.Set as Set

type ValueSet = Set.Set Int

data Button
    = Append Int          -- append X
    | Multiply Int        -- multiply by X
    | Divide Int          -- divide by X
    | Replace Int Int     -- replace X with Y
    | ToOctal             -- no operand
    | RemoveLast
    deriving (Show)


press :: Button -> Int -> Int
press (Append x) n = read (show n ++ show x)
press (Multiply x) n = n * x
press (Divide x) n = div n x
press (Replace x y) n = read (map (\c -> if c /= intToDigit(x) then c else intToDigit(y)) (show n))
press ToOctal n = octal n
press RemoveLast n = div n 10

octal :: Int -> Int
octal 0 = 0
octal n = (mod n 8) + 10 * octal (div n 8)

parseButton :: String -> Button
parseButton "oct" = ToOctal
parseButton "bksp" = RemoveLast
parseButton ( '*' : x ) = Multiply (read x)
parseButton ( '/' : x ) = Divide (read x)
parseButton s = case splitOn "->" s of
    [x,y] -> Replace (read x) (read y)
    _ -> Append (read s)

parseLine :: String -> [Button]
parseLine line = map (parseButton . filter (\c -> notElem c "[]")) (splitOn " " line)

-- all numbers you can reach from these numbers with one more press
step :: [Button] -> ValueSet -> (Int -> Bool) -> ValueSet
step buttons values limiter = Set.fromList (filter limiter [ press b v | v <- Set.toList values, b <- buttons ])

reachable :: [Button] -> Int -> ValueSet -> (Int -> Bool) -> ValueSet
reachable _ 0 values _ = values
reachable buttons presses values limiter = reachable buttons (presses - 1) (step buttons values limiter) limiter

explore :: [Button] -> (Int -> Bool) -> ValueSet -> ValueSet -> ValueSet
explore buttons limiter seen new
    | Set.null new = seen --no new numbers to explore
    | otherwise    = explore buttons limiter (Set.union seen newer) newer
    where
      newer = Set.difference (step buttons new limiter) seen


part1 :: String -> String
part1 input = show $ sum $ reachable (parseLine(head (lines input))) 3 (Set.singleton 0) (const True) 

part2 :: String -> String
part2 input = show $ sum $ explore (parseLine(head (lines input))) (<= maxValue) (Set.singleton 0) (Set.singleton 0)
  where maxValue = 9999
