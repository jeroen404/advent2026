module Main (main) where

import Control.Exception (evaluate)
import Data.Maybe (fromMaybe)
import GHC.Clock (getMonotonicTime)
import System.Environment (getArgs)
import Text.Printf (printf)
import Text.Read (readMaybe)

import qualified Day01
import qualified Day02
import qualified Day03
import qualified Day04
import qualified Day05
import qualified Day06
import qualified Day07
import qualified Day08
import qualified Day09
import qualified Day10
import qualified Day11
import qualified Day12

-- Every day has two parts. Each part takes the whole puzzle input as text
-- and returns the answer as text.
days :: [(Int, (String -> String, String -> String))]
days =
  [ (1, (Day01.part1, Day01.part2))
  , (2, (Day02.part1, Day02.part2))
  , (3, (Day03.part1, Day03.part2))
  , (4, (Day04.part1, Day04.part2))
  , (5, (Day05.part1, Day05.part2))
  , (6, (Day06.part1, Day06.part2))
  , (7, (Day07.part1, Day07.part2))
  , (8, (Day08.part1, Day08.part2))
  , (9, (Day09.part1, Day09.part2))
  , (10, (Day10.part1, Day10.part2))
  , (11, (Day11.part1, Day11.part2))
  , (12, (Day12.part1, Day12.part2))
  ]

-- Usage:
--   cabal run aoc -- 3                              reads input/day03.txt
--   cabal run aoc -- 3 input/day03-example.txt      reads the given file
main :: IO ()
main = do
  args <- getArgs
  case args of
    [day] -> solveDay day Nothing
    [day, file] -> solveDay day (Just file)
    _ -> putStrLn "usage: cabal run aoc -- DAY [INPUT_FILE]"

solveDay :: String -> Maybe FilePath -> IO ()
solveDay dayArg fileArg =
  case readMaybe dayArg of
    Nothing -> putStrLn ("not a day number: " ++ dayArg)
    Just n -> case lookup n days of
      Nothing -> putStrLn ("day " ++ show n ++ " is not in the `days` list in app/Main.hs")
      Just (part1, part2) -> do
        let file = fromMaybe (printf "input/day%02d.txt" n) fileArg
        input <- readFile file
        -- readFile is lazy: read the whole file now, so reading it isn't timed as part of part 1
        _ <- evaluate (length input)
        runPart "Part 1" part1 input
        runPart "Part 2" part2 input

-- Runs one part on the input and prints its answer and how long it took.
-- Only the part itself is timed, not reading the input or printing.
runPart :: String -> (String -> String) -> String -> IO ()
runPart label part input = do
  start <- getMonotonicTime
  -- Haskell is lazy: without forcing, the answer would only be computed
  -- while printing, after the clock has already stopped.
  answer <- evaluate (forceString (part input))
  end <- getMonotonicTime
  printf "%s: %s  (%s)\n" label answer (formatDuration (end - start))

-- Returns the same string, but evaluating it computes every character.
forceString :: String -> String
forceString s = foldr seq () s `seq` s

formatDuration :: Double -> String
formatDuration secs
  | secs < 1 = printf "%.2f ms" (secs * 1000)
  | otherwise = printf "%.2f s" secs
