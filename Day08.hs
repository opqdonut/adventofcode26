module Day08 where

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
-- n = k*(k+1)/2
-- 2n = k*(k+1)
-- -k^2-k+2n = 0
-- k=(1+-sqrt(1+4*2n))/-2
--  =(sqrt(1+4*2n)-1)/2
roundDownTriangle :: Int -> Int
roundDownTriangle n = floor $ (sqrt (1+4*2*fromIntegral (n-1))-1)/2

-- 1-based indexes!
reduceIndex seedLength n
    | n<=seedLength = n
    | otherwise = reduceIndex seedLength index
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
