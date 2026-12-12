{-# OPTIONS_GHC -fmax-pmcheck-models=100 #-}

module Day07 (part1, part2) where

import Data.List.Split (splitOn)
import qualified Data.Map as Map
import Control.Monad (guard)

-- https://adventofcode.com/2026/day/7

data Rule 
    = At Int Int -- At x y absolute
    | From Int Int String -- relative position from string
    | Between String String -- exactly between two strings
    deriving (Show, Eq)


parseLine :: String -> (String, Rule)
parseLine line = case words line of
    (name:"is":rulepart) -> (name, parseRule rulepart)
    _                    -> error ("Invalid line format at line: " ++ line)

parseRule :: [String] -> Rule
parseRule ["at", xy]               = let (x, y) = parsePair xy in At x y
parseRule [xy, "from", other]      = let (x, y) = parsePair xy in From x y other
parseRule ["between", a, "and", b] = Between a b
parseRule ws                       = error ("bad rule: " ++ unwords ws)

-- make the compiler happy
parsePair :: String -> (Int, Int)
parsePair s = case splitOn "," (filter (/= '+') s) of
    [x, y] -> (read x, read y)
    _      -> error ("bad pair: " ++ s)


solve :: Rule -> Map.Map String (Int, Int) -> Maybe (Int, Int)
solve (From x y s) known = case Map.lookup s known of
    Just (sx, sy) -> Just (sx + x, sy + y)
    Nothing       -> Nothing
solve (At x y) _ = Just (x, y)
solve (Between a b) known = do
    (ax, ay) <- Map.lookup a known
    (bx, by) <- Map.lookup b known
    pure (div (ax + bx) 2, div (ay + by) 2)

    

-- go over all the rules and see if the arguments have a know position
solveStep :: [(String, Rule)] -> Map.Map String (Int, Int) -> Map.Map String (Int, Int)
solveStep rules alreadySolved = Map.fromList $ do
    (name, rule) <- rules
    guard (Map.notMember name alreadySolved)
    case solve rule alreadySolved of
        Just pos -> [(name, pos)]
        Nothing  -> []

solver :: [(String, Rule)] -> Map.Map String (Int, Int) -> Map.Map String (Int, Int) 
solver rules alreadySolved
    | Map.null newSolved = alreadySolved
    | otherwise = solver rules (Map.union alreadySolved newSolved)
        where newSolved = Map.difference (solveStep rules alreadySolved) alreadySolved

part1 :: String -> String
part1 input = show ((solver(map parseLine (lines input)) Map.empty ) Map.! "SHOVEL")

part2 :: String -> String
part2 _ = show ("whack elves with newfound shovel until they solve their own linear algebra problems")
