module Day02 where

import Data.List
import Data.Maybe

waypoints = "roygbv"

modulo = length waypoints

waypoint2offset c = fromJust $ elemIndex c waypoints

step :: Int -> Char -> Int
step pos wp = pos + if delta==0 then modulo else delta
    where current = mod pos modulo
          target = waypoint2offset wp
          delta = mod (target - current) modulo

solve1 = foldl' step 0

-- 16
example1 = solve1 "obbvb"

-- rearrange the input to move as far away as possible
-- this will always be of the form r*v*b*g*y*o*

rearrange inp = concatMap pick "rvbgyo"
    where pick c = filter (==c) inp

solve2 = solve1 . rearrange

-- 55
example2a = solve2 "groovyyoyo"
-- 103
example2b = solve2 "roygbvroygbvroygbv"

main = do
  input <- init <$> readFile "Day02.input"
  print $ solve1 input
  print $ solve2 input
