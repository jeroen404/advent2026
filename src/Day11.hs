module Day11 (part1, part2) where

import Data.List (sort)

-- https://adventofcode.com/2026/day/11

type Instruction = (Op, Cond)
type Range = (Int, Int)

data Op   = Add Int 
          | SubFrom Int
           deriving Show
data Cond = Always | Less Int | Greater Int
           deriving Show

parseInstruction :: [String] -> Instruction
parseInstruction  ("acc":"=":"acc":"+":x:rest) = (Add (read x), parseCond rest)
parseInstruction  ("acc":"=":x:"+":"acc":rest) = (Add (read x), parseCond rest)
parseInstruction  ("acc":"=":"acc":"-":x:rest) = (Add ((read x) * (-1)), parseCond rest)
parseInstruction  ("acc":"=":x:"-":"acc":rest) = (SubFrom (read x), parseCond rest)
parseInstruction _ = error "invalid instruction"

parseCond :: [String] -> Cond
parseCond [] = Always
parseCond ["if","acc","<",x] = Less (read x)
parseCond ["if","acc",">",x] = Greater (read x)
parseCond _ = error "invalid condition"

execInstruction :: Int -> Instruction -> Int
execInstruction acc (Add x, cond) = if evalCond acc cond then acc + x else acc
execInstruction acc (SubFrom x, cond) = if evalCond acc cond then x - acc else acc

evalCond :: Int -> Cond -> Bool
evalCond _ Always = True
evalCond acc (Less x) = acc < x
evalCond acc (Greater x) = acc > x

undoOp :: Op -> Range -> Range
undoOp (Add c)     (lo, hi) = (lo - c, hi - c)
undoOp (SubFrom c) (lo, hi) = (c - hi, c - lo)

undo :: Instruction -> [Range] -> [Range]
undo (op, cond) ranges = mergeRanges (sort (filter nonEmpty (ran ++ skipped)))
  where
    ran     = [ condRange cond (undoOp op r) | r <- ranges ]
    skipped = case cond of
        Always    -> []
        Less x    -> [ condRange (Greater (x - 1)) r | r <- ranges ]
        Greater x -> [ condRange (Less (x + 1)) r | r <- ranges ]
    nonEmpty (lo, hi) = lo <= hi

condRange :: Cond -> Range -> Range
condRange Always (lo, hi) = (lo, hi)
condRange (Less x) (lo, hi) = (lo, min hi (x - 1))
condRange (Greater x) (lo, hi) = (max lo (x + 1), hi)

mergeRanges :: [Range] -> [Range]
mergeRanges [] = []
mergeRanges [r] = [r]
mergeRanges ((lo1, hi1):(lo2, hi2):rest)
    | hi1 < lo2 - 1 = (lo1, hi1) : mergeRanges ((lo2, hi2):rest)
    | otherwise = mergeRanges ((lo1, max hi1 hi2):rest)

sizeRange :: Range -> Int
sizeRange (lo, hi) = max 0 (hi - lo + 1)

part1 :: String -> String
part1 input = show (foldl execInstruction start instructions)
    where 
        instructions = map (parseInstruction . words) (lines input)
        start = 2026

part2 :: String -> String
part2 input = show ( sum (map sizeRange (foldr undo start instructions)))
    where 
        instructions = map (parseInstruction . words) (lines input)
        start = [(2026, 2026)]
