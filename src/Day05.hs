{-# OPTIONS_GHC -Wno-x-partial #-}
module Day05 (part1, part2) where
import Data.Char (intToDigit)
import Data.List.Split (splitOn)
import qualified Data.Set as Set
import Control.Monad (replicateM)
-- https://adventofcode.com/2026/day/5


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

buttonPermute :: [Button] -> Int -> [[Button]]
buttonPermute buttonlist n = replicateM n buttonlist

calculate :: [Button] -> Int -> Int
calculate [] n = n
calculate (b:bs) n = calculate bs (press b n)

allSolutions :: [Button] -> Int -> Int -> [Int]
allSolutions buttonlist n start = Set.toList $ Set.fromList [calculate perm start | perm <- buttonPermute buttonlist n]

part1 :: String -> String
part1 input = show $ sum $ allSolutions (parseLine(head (lines input))) 3 0

part2 :: String -> String
part2 _ = "not solved yet"
