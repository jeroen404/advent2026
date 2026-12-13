{-# OPTIONS_GHC -Wno-x-partial #-}
module Day09 (part1, part2) where

-- https://adventofcode.com/2026/day/9

import Data.List (find)
import Data.Array ( Array, (//), array, assocs )   
import Data.Array.IArray ((!?))


type Pos = (Int, Int)
type Grid = Array Pos Char
type PosSolver = Grid -> Pos -> Maybe Pipe

data Direction = N | S | E | W
    deriving (Show, Eq)

opposite :: Direction -> Direction
opposite N = S
opposite S = N
opposite E = W
opposite W = E

-- Direction to x,y offset
directionOffset :: Direction -> (Int, Int)
directionOffset N = (0, -1)
directionOffset S = (0, 1)
directionOffset E = (1, 0)
directionOffset W = (-1, 0)

move :: Pos -> Direction -> Pos
move (x, y) dir = (x + dx, y + dy)
    where (dx, dy) = directionOffset dir

data IsSide = Yes | No | Unknown
    deriving (Show, Eq)

data Pipe = Pipe
    { symbol :: Char,
     directions :: (Direction, Direction),
     cost :: Int
    }
    deriving (Show, Eq)

pipeConnection :: Pipe -> Direction -> Bool
pipeConnection pipe dir = dir == fst (directions pipe) || dir == snd (directions pipe)

pipeTypeMap :: [(Char, Pipe)]
pipeTypeMap = [
    ('|', Pipe '|' (N, S) 2),
    ('-', Pipe '-' (E, W) 3),
    ('L', Pipe 'L' (N, E) 11),
    ('J', Pipe 'J' (N, W) 13),
    ('7', Pipe '7' (S, W) 7),
    ('F', Pipe 'F' (S, E) 5)
    ]

side :: Grid -> Pos -> Direction -> IsSide
side grid pos dir = case grid !? (move pos dir) of
    Nothing  -> No        -- off the board
    Just '#' -> No
    Just '.' -> Unknown
    Just c   -> case lookup c pipeTypeMap of
        Just pipe | pipeConnection pipe (opposite dir) -> Yes
        _                                              -> No

-- follow a trace until a '.' is met
-- incomingDir is the "from" direction, not the movement
trace :: Grid -> Pos -> Direction -> Pos
trace grid pos incomingDir = case grid !? pos of
    Just '.' -> pos
    Just '#' -> pos
    Just c   -> case lookup c pipeTypeMap of
        Just pipe | pipeConnection pipe incomingDir ->
            trace grid nextPos (opposite outgoingDir)
                where 
                    outgoingDir = if incomingDir == fst (directions pipe) then snd (directions pipe) else fst (directions pipe)
                    nextPos = move pos outgoingDir
        _ -> pos
    Nothing -> pos

pipeWith :: [Direction] -> Maybe Pipe
pipeWith dirs = find (\pipe -> all (pipeConnection pipe) dirs) (map snd pipeTypeMap)

pickPipe :: [Direction] -> [Direction] -> Maybe Pipe
pickPipe yes unknown
      | length yes == 2                  = pipeWith yes
      | length yes + length unknown == 2 = pipeWith (yes ++ unknown)
      | otherwise                        = Nothing
-- part 1
solvePos :: PosSolver
solvePos grid pos =
    pickPipe yes unknown
    where
        sides   = [ (dir, side grid pos dir) | dir <- [N, S, E, W] ]
        yes     = [ dir | (dir, Yes) <- sides ]
        unknown = [ dir | (dir, Unknown) <- sides ]
-- part 2
solvePosLoop :: PosSolver
solvePosLoop grid pos = 
    pickPipe yes unknown
    where
        sides   = [ (dir, side grid pos dir) | dir <- [N, S, E, W] ]
        yes     = [ dir | (dir, Yes) <- sides ]
        unknown = case yes of
            -- when there is only one "yes" direction, exclude the one that leads back to it in a trace, so don't make loops
            -- a trick I totally came up with on my own and not whispered by mr robot
            [d] -> [ dir | (dir, Unknown) <- sides, move pos dir /= trace grid (move pos d) (opposite d) ]
            _   -> [ dir | (dir, Unknown) <- sides ]


solveStep :: PosSolver -> Grid -> [(Pos, Char)]
solveStep solverFn grid =
      [ (pos, symbol pipe) | (pos, '.') <- assocs grid, Just pipe <- [solverFn grid pos] ]

solver :: PosSolver -> Grid -> Grid
solver solverFn grid
    | null new  = grid
    | otherwise = solver solverFn (grid // new)
  where new = solveStep solverFn grid


-- printerhead cost
positionCost :: Pos -> Int
positionCost (x, y) = 1 + y + 1000 * x

totalGridCost :: Grid -> Int
totalGridCost grid = sum [ (cost pipe * positionCost pos) | (pos, c) <- assocs grid, Just pipe <- [lookup c pipeTypeMap] ]

parseGrid :: [String] -> Grid
parseGrid input = array ((0, 0), (maxX, maxY)) [
    ((x, y), c) | (y, row) <- zip [0..] input, (x, c) <- zip [0..] row ]
    where
        maxY = length input - 1
        maxX = length (head input) - 1

part1 :: String -> String
part1 input = show (totalGridCost (solver solvePos startGrid))
    where startGrid = parseGrid (lines input)

part2 :: String -> String
part2 input = show (totalGridCost (solver solvePosLoop startGrid))
    where startGrid = parseGrid (lines input)
