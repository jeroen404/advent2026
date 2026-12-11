{-# OPTIONS_GHC -Wno-x-partial #-}
module Day06 (part1, part2) where

import Data.List.Split (splitOn)
import qualified Data.Map as Map
import qualified Data.Set as Set
import Data.List (nub)
import qualified GHC.TypeNats as Confusing

-- https://adventofcode.com/2026/day/6

connections :: Int -> [Int] -> [(Int,[Int])]
connections light neighbours = [(light, neighbours)] ++ [(x, [light]) | x <- neighbours]

connectionsMerge :: [(Int, [Int])] -> Map.Map Int [Int]
connectionsMerge = Map.fromListWith (++)

parseLine :: String -> [(Int, [Int])]
parseLine line = case splitOn "-" line of
  [light, neighboursStr] -> connections (read light) (map read (splitOn "," neighboursStr))
  _ -> error ("Invalid line format on line: " ++ line)

cornerLights :: Map.Map Int [Int] -> [Int]
cornerLights conns = [light | (light, neighbours) <- Map.toList conns, length neighbours == 2]

-- make a distance map from the light graph, starting at a light (singleton set with distance 0)
bfs :: Map.Map Int [Int] -> Map.Map Int Int -> Set.Set Int -> Int -> Map.Map Int Int
bfs graph dist frontier d
    | Set.null frontier = dist
    | otherwise         = bfs graph newDist next (d + 1)
    where
      -- neighbours of the frontier lights that don't have a distance yet
      next    = Set.fromList [ n | l <- Set.toList frontier, n <- Map.findWithDefault [] l graph, Map.notMember n dist ]
      -- give those new lights distance d + 1
      newDist = Map.union dist (Map.fromList [ (n, d + 1) | n <- Set.toList next ])

lightDistance :: Map.Map Int [Int] -> Int -> Map.Map Int Int
lightDistance graph light = bfs graph (Map.singleton light 0) (Set.singleton light) 0

lightDistances :: Map.Map Int [Int] -> [Int] -> Map.Map Int (Map.Map Int Int)                                                                                                                     
lightDistances graph lights = Map.fromList [(l, lightDistance graph l) | l <- lights]

findCommonDistanceLight :: [Map.Map Int Int] -> Int
findCommonDistanceLight dists = head [l | l <- allLights,  length (nub (map (Map.lookup l ) dists)) == 1]
    where allLights = Map.keys(head dists)

-- Part 2 works in two coordinate systems:
--
-- 1. OUR coordinates: we choose a corner A as (0,0) and a neighbouring
--    corner B as (width,0). From the BFS distances to A and B we can work
--    out every light's (x,y):
--      distA = x + y,  distB = (width - x) + y
--    There are 8 ways to pick (A, B): 4 corners × 2 neighbours. These are
--    the 8 rotations and flips.
--
-- 2. The PUZZLE's coordinates: the same grid, slid somewhere else.
--    offset = (puzzle position of light 1) - (our position of light 1)
--    The (A, B) pair is right when lights 1, 2 and 3 all need the SAME offset.
--
-- Answer = (our position of light 2026) + offset
--
-- Confusing...

-- cornerA is (0,0) and cornerB is a neighbouring corner at (width,0) or (0,width)
coordinates :: Int -> Int -> Int -> (Int, Int)
coordinates distCornerA distCornerB width = (x, y)
    where
      x = div (distCornerA - distCornerB + width) 2
      y = div (distCornerB + distCornerA - width) 2

coordinatesAll :: Map.Map Int Int -> Map.Map Int Int -> Int -> Map.Map Int (Int, Int)
coordinatesAll distMapCornerA distMapCornerB width = Map.fromList [(l, coordinates (distMapCornerA Map.! l) (distMapCornerB Map.! l) width) | l <- allLights]
    where allLights = Map.keys distMapCornerA

offset :: (Int, Int) -> (Int, Int) -> (Int, Int)
offset (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)

addPos :: (Int, Int) -> (Int, Int) -> (Int, Int)
addPos (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

coordinatesAreGood :: Map.Map Int (Int, Int) -> Bool
coordinatesAreGood coordsMap = offset1 == offset2 && offset2 == offset3
    where
    offset1 = offset (coordsMap Map.! 1) (47,30)
    offset2 = offset (coordsMap Map.! 2) (29,59)
    offset3 = offset (coordsMap Map.! 3) (56,35)
    
-- iterate over all 8 corner pairs between rotating and flipping and give their coordinates maps
iterateCornerPairs :: Map.Map Int [Int] -> [Map.Map Int (Int, Int)]
iterateCornerPairs graph = [coordinatesAll (cornerDists Map.! c1) (cornerDists Map.! c2) width | (c1, c2) <- cornerPairs]
    where 
      corners = cornerLights graph
      cornerDists = lightDistances graph corners
      width = minimum [ (cornerDists Map.! c1) Map.! c2 | c1 <- corners, c2 <- corners, c1 /= c2 ]
      cornerPairs = [(c1, c2) | c1 <- corners, c2 <- corners, (cornerDists Map.! c1) Map.! c2 == width ]


part1 :: String -> String
part1 input = show (findCommonDistanceLight (Map.elems (lightDistances graph corners)))
    where 
        graph = connectionsMerge (concatMap parseLine (lines input))
        corners = cornerLights graph

part2 :: String -> String
part2 input = show (addPos (solution Map.! 2026)  (offset (solution Map.! 1) (47,30))) -- add correction for puzzle coordinates
    where 
        graph = connectionsMerge (concatMap parseLine (lines input))
        cornerPairsCoords = iterateCornerPairs graph
        solution = head [ coordsMap | coordsMap <- cornerPairsCoords, coordinatesAreGood coordsMap]
