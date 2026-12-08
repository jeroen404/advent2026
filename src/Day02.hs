{-# OPTIONS_GHC -Wno-x-partial #-}

module Day02 (part1, part2) where

-- https://adventofcode.com/2026/day/2

waypoints :: [(Char, Int)]
waypoints = zip "roygbv" [1..]

maxDistanceWaypoints :: String 
maxDistanceWaypoints = "rvbgyo"

distance :: Char -> Char -> Int
distance a b = longMod (mod (lookupWaypoint b - lookupWaypoint a) (length waypoints))
  where
    lookupWaypoint c = case lookup c waypoints of
      Just n -> n
      Nothing -> error "Invalid waypoint"
    longMod n = if n == 0 then length waypoints else n

totalDistance :: String -> Int
totalDistance path = sum $ zipWith distance path (drop 1 path)

maxPath :: String -> String
maxPath path = concatMap (\x -> filter (== x) path) maxDistanceWaypoints


part1 :: String -> String
part1 input = show (totalDistance ('r' : head (lines input)))

part2 :: String -> String
part2 input = show (totalDistance (maxPath ('r' : head (lines input))))
