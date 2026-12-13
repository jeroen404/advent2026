module Day08 (part1, part2) where

-- https://adventofcode.com/2026/day/8

parseInput :: [String] -> (String, Int, Int)
parseInput ["Seed:" , seed, "Password", "start:" , start, "Password", "length:" , len] = (seed, read start, read len)
parseInput _ = error "Invalid input format"

--  Length after step N: L(N) = seedLength + N·(N+1)/2. Each step adds N letters, and 1+2+…+N = N(N+1)/2
lengthAfterSteps :: Int -> Int -> Int
lengthAfterSteps n seedLength = seedLength + div (n * (n + 1)) 2

-- Which step wrote position q: the step N where L(N−1) ≤ q < L(N)
-- N ≈ sqrt(2·(q − seedLength)), but N can be off by +/- 1
getN :: Int -> Int -> Int
getN q seedLength
    | lengthAfterSteps estimate seedLength <= q = estimate + 1
    | otherwise                                 = estimate 
    where estimate = floor (sqrt (2 * fromIntegral (q - seedLength)) :: Double)
    
-- step N copies positions N−1 … 2N−2 in reverse order. So the letter at offset k = q − L(N−1) in the new block came from position 2N − 2 − k
getPosPrev :: Int -> Int -> Int -> Int
getPosPrev q n seedLength = 2 * n - 2 - k
    where k = q - lengthAfterSteps (n - 1) seedLength

get :: String -> Int -> Char
get seed pos
  | pos < length seed = seed !! pos 
  | otherwise          = get seed revOffset
    where
        n = getN pos (length seed)
        revOffset = getPosPrev pos n (length seed)

part1 :: String -> String
part1 input = show ( map (\pos -> get seed pos) [(start - 1)..start+len-2])
    where 
        (seed, start, len) = parseInput (words input)
    

part2 :: String -> String
part2 input = show(map (\pos -> get seed pos) [(realStart - 1)..realStart+len-2])
    where 
        (seed, start, len) = parseInput (words input)
        realStart = start + 100000000000000


-- passwordStep :: Int -> String -> String
-- passwordStep n s = s ++ reverse (take n (drop (n - 1) s))

-- passwordHash :: String -> Int -> Int -> String
-- passwordHash seed passwordStart passwordLength = snd (until longEnough step (1, seed))
--     where 
--         longEnough ( _ , s) = length s >= passwordStart + passwordLength
--         step (n , s) = (n + 1, passwordStep n s)
-- part1 :: String -> String
-- part1 input = show (
--     let (seed, start, len) = parseInput (words input)
--     in take len (drop (start - 1) (passwordHash seed start len))
--     )