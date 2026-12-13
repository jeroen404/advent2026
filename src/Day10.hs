{-# OPTIONS_GHC -Wno-x-partial #-}
module Day10 (part1, part2) where

import qualified Data.Set as Set
import qualified Data.Map as Map
import Data.Array ( Array, (//), array, assocs, bounds, listArray, (!) )
import Data.Array.IArray ((!?))   
import Data.List.Split (splitOn)

-- https://adventofcode.com/2026/day/10

type Position = (Int, Int)
type SectorGrid = Array Position Char
type DistanceMap = Array Position Int
type State = [Position]

directions :: [Position]
directions = [(1, 0), (-1, 0), (0, 1), (0, -1)]

-- type ObjectMap = Map.Map Char [Position]

sectorObjectLocations :: SectorGrid -> Char -> [Position]
sectorObjectLocations grid c = [pos | (pos, ch) <- assocs grid, ch == c]

neighbours :: Position -> [Position]
neighbours (x, y) = [(x-1, y), (x+1, y), (x, y-1), (x, y+1)]

bfs_mapper :: SectorGrid -> Set.Set Position -> Map.Map Position Int  -> Int -> Map.Map Position Int 
bfs_mapper grid frontier distMap d
    | Set.null frontier = distMap
    | otherwise  = bfs_mapper grid newFrontier newDistMap (d + 1)
        where
            newFrontier = Set.fromList [ n | p <- Set.toList frontier, 
                                        n <- neighbours p,
                                        grid !? n /= Just '#', 
                                        Map.notMember n distMap ]
            newDistMap = Map.union distMap (Map.fromList [ (n, d + 1) | n <- Set.toList newFrontier ])

sectorDistanceMap :: SectorGrid -> DistanceMap
sectorDistanceMap grid = listArray (bounds grid) (repeat maxBound) // Map.toList distMap
  where shelters = sectorObjectLocations grid 'S'
        distMap  = bfs_mapper grid (Set.fromList shelters) (Map.fromList [ (s, 0) | s <- shelters ]) 0


-- move one robot one step, unless there is a wall
moveRobot :: SectorGrid -> Position -> Position -> Position
moveRobot grid (dx, dy) (x, y)
    | grid !? next == Just '#' = (x, y)
    | otherwise = next
   where next = (x + dx, y + dy)

-- one broadcast instruction: every robot tries the same direction
moveAll :: SectorGrid -> State -> Position -> State
moveAll grid robots dir = map (moveRobot grid dir) robots

-- lower bound: the robot furthest from its shelter needs at least that many instructions
estimate :: DistanceMap -> State -> Int
estimate dm robots = maximum [ dm ! p | p <- robots ]

-- queue: (steps + estimate, steps, robots), Set.minView gives the smallest first
-- best:  fewest steps found so far for each state
astar :: SectorGrid -> DistanceMap -> Set.Set (Int, Int, State) -> Map.Map State Int -> Int
astar grid dm queue best = case Set.minView queue of
    Nothing -> error "no solution"
    Just ((_, steps, robots), rest)
        | estimate dm robots == 0 -> steps
        | otherwise -> astar grid dm newQueue newBest
      where
        next     = [ n | n <- map (moveAll grid robots) directions,
                         Map.findWithDefault maxBound n best > steps + 1 ]
        newQueue = Set.union rest (Set.fromList [ (steps + 1 + estimate dm n, steps + 1, n) | n <- next ])
        newBest  = Map.union (Map.fromList [ (n, steps + 1) | n <- next ]) best

sectorInstructions :: SectorGrid -> Int
sectorInstructions grid = astar grid dm (Set.singleton (estimate dm start, 0, start)) (Map.singleton start 0)
  where dm    = sectorDistanceMap grid
        start = sectorObjectLocations grid '@'

sectorTotalDistanceToShelter :: SectorGrid -> Int
sectorTotalDistanceToShelter grid = sum [sectorDistanceMap grid ! pos | pos <- robotPositions]
    where robotPositions = sectorObjectLocations grid '@'

parseSectorGrid :: [String] -> SectorGrid
parseSectorGrid input = array ((0,0), (maxX, maxY)) [((x, y), c) | (y, row) <- zip [0..] input, (x, c) <- zip [0..] row]
  where maxY = length input - 1
        maxX = length (head input) - 1

parseInput :: String -> [SectorGrid]
parseInput input = map (parseSectorGrid . lines) (splitOn "\n\n" input)

part1 :: String -> String
part1 input = show ( product (map sectorTotalDistanceToShelter (parseInput input)))
-- part1 input =  show (parseInput input)   

part2 :: String -> String
part2 input = show (product (map sectorInstructions (parseInput input)))
