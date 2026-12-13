module Day03 (part1, part2) where

-- https://adventofcode.com/2026/day/3

import qualified Data.Set as Set

type Pos = (Int, Int)

give_x :: String -> [Int]
give_x line = map snd (filter (\(c, _) -> c == '#') (zip line [0..]))

coordsInLine :: (String, Int) -> [Pos]
coordsInLine (line, y) = map (\x -> (x, y)) (give_x line)

trees :: String -> [Pos]
trees input = concatMap coordsInLine (zip (lines input) [0..])

 -- only checks higher x and y coordinates to avoid double counting
squares :: [Pos] -> [(Pos, Pos)]
squares coords = [ ((x1, y1), (x2, y2)) | (x1, y1) <- coords, (x2, y2) <- coords,
         x2 > x1, y2 > y1, x2 - x1 == y2 - y1, 
         Set.member (x2, y1) treeSet, Set.member (x1, y2) treeSet  ]
    where
        treeSet = Set.fromList coords -- much faster membership check than list

corner1 :: Pos -> Pos -> Pos
corner1 (x1, y1) (x2, y2) = (x1 - (y2 - y1), y1 + (x2 - x1))

corner2 :: Pos -> Pos -> Pos
corner2 (x1, y1) (x2, y2) = (x2 - (y2 - y1), y2 + (x2 - x1))

  -- each square has one side pointing right and down (or straight right),
  -- so x2 > x1 && y2 >= y1 counts every square once
squaresRotated :: [Pos] -> [(Pos, Pos)]
squaresRotated coords = [ ((x1, y1), (x2, y2)) | (x1, y1) <- coords, (x2, y2) <- coords, 
        x2 > x1, y2 >= y1, 
        Set.member (corner1 (x1, y1) (x2, y2)) treeSet, 
        Set.member (corner2 (x1, y1) (x2, y2)) treeSet  ]
    where
        treeSet = Set.fromList coords

part1 :: String -> String
part1 input = show (length (squares (trees input)))

part2 :: String -> String
part2 input = show (length (squaresRotated (trees input)))
