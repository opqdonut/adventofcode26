module Day06 where

import qualified Data.IntMap as M
import Data.List
import Data.Ord
import Debug.Trace

type Graph = M.IntMap [Int]

edge :: Int -> Int -> Graph -> Graph
edge u v = M.insertWith (++) u [v] . M.insertWith (++) v [u]

parseLine :: String -> Graph -> Graph
parseLine l g = foldl' (flip $ edge u) g vs
    where (u','-':vs') = break (=='-') l
          u = read u'
          vs :: [Int]
          vs = read $ "["++vs'++"]"

parse s = foldl' (flip $ parseLine) M.empty (lines s)

corners g = [ v | (v,[_,_]) <- M.assocs g ]

type Dist = M.IntMap Int

go g dists d [] = dists
go g dists d front = go g dists' (d+1) front'
    where front' = nub [ n | f <- front, n <- M.findWithDefault [] f g, not $ M.member n dists ]
          dists' = M.union dists $ M.fromList [ (n,d) | n <- front' ]

flood g inits = go g dist0 1 inits
    where dist0 = M.fromList [(i,0) | i<-inits]

solve1 g = fst $ maximumBy (comparing snd) $ M.assocs dist
    where cs = corners g
          dist = flood g cs

main = do
  g <- parse <$> readFile "Day06.input"
  print $ solve1 g
  -- Let's check if the squares are of size 1. Then the distance between ID 1 and ID 2 should be:
  -- 47-29+59-30 = 47
  -- And between 1 and 3:
  -- 56-47+35-30 = 14
  let distsFromOne = flood g [1]
  putStrLn "Should be 47:"
  print $ distsFromOne M.! 2
  putStrLn "Should be 14:"
  print $ distsFromOne M.! 3
  -- Yep, that checks out. We can triangulate 2026.
  print $ solve2 g

{-
We can build a cartesian coordinate system by looking at sum and difference
of distances from two adjacent corners!

0123
1234
2345

2345
1234
0123

+:
2468
2468
2468

-:
-2 -2 -2 -2
 0  0  0  0
 2  2  2  2
-}

coordinates g = (x,y)
    where c1:others = corners g
          dc1 = flood g [c1]
          -- c2 should be adjacent to c1
          c2:_ = sortBy (comparing (dc1 M.!)) others
          dc2 = flood g [c2]
          x = M.map (`div`2) $ M.intersectionWith (+) dc1 dc2
          y = M.map (`div`2) $ M.intersectionWith (-) dc1 dc2

solve2 g = (x2026,y2026)
    where (a,b) = coordinates g
          -- identify x: x2<x1<x3
          (a1,a2,a3) = (a M.! 1,a M.! 2,a M.! 3)
          (b1,b2,b3) = (b M.! 1,b M.! 2,b M.! 3)
          (x,y') | a2 < a1 && a2 < a3 = (a,b)
                 | a2 > a1 && a2 > a3 = (M.map negate a,b)
                 | b2 < b1 && b2 < b3 = (b,a)
                 | b2 > b1 && b2 > b3 = (M.map negate b,a)
          -- flip y if needed: y1<y3<y2
          y | y' M.! 1 < y' M.! 2 = y'
            | otherwise = M.map negate y'
          -- offset to bring p1 to 47,30
          (x1,y1) = ((x M.! 1),(y M.! 1))
          dx = 47-x1
          dy = 30-y1
          (x2026,y2026) = ((x M.! 2026)+dx,(y M.! 2026)+dy)
