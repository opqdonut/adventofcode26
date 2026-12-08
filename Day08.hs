module Day08 where

import Debug.Trace

seed = "spwrnjck"
passStart :: Int
passStart = 1680
passLength :: Int
passLength = 16

suffix s n = reverse (take n $ drop (n-1) $ s)

tieTheKnot s = out
    where out = concat (s:map (suffix out) [1..])

solve1 = take passLength $ drop (passStart-1) $ tieTheKnot seed

passStart2 = passStart + 100000000000000

-- the suffixes start at triangular number indices: 1, 3=1+2, 6=1+2+3
triangle k = k*(k+1)`div`2

-- find highest k such that n > triangle k
roundDownTriangle :: Int -> Int
roundDownTriangle n = go guess (triangle (guess-1))
    where guess = pred $ floor $ sqrt $ fromIntegral $ 2*n
          go k sum
              | sum+k >= n = k-1
              | otherwise = go (k+1) (sum+k)

-- 1-based indexes!
reduceIndex seedLength n
    | n<=seedLength = n
    | otherwise = {-trace (show n++"-->"++show index++"["++show n'++"] (round"++show round++" roundStart"++show roundStart++" indexInRound"++show indexInRound++")") $-} reduceIndex seedLength index
    where n' = n-seedLength
          k = roundDownTriangle n'
          round = k+1
          roundStart = triangle k
          indexInRound = n'-roundStart
          index = round + round - indexInRound

-- 1-based indexes!
getCharAt seed n = seed !! (reduceIndex (length seed) (n) - 1)

solve1' = map (getCharAt seed) [passStart..passStart+passLength-1]

test = map (getCharAt "abcde") [1..]
-- Was:    abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc
-- Should: abcdeacbedccaedebcaecdebcaaccdebcdeaccdebbedeaccdeacbedeaccdceacbedeacc

solve2 = map (getCharAt seed) [passStart2..passStart2+passLength-1]

main = do
  print $ solve1
  print $ solve1'
  print $ solve2
