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
go g dists d front = trace (show $ length front') $ go g dists' (d+1) front'
    where front' = nub [ n | f <- front, n <- M.findWithDefault [] f g, not $ M.member n dists ]
          dists' = M.union dists $ M.fromList [ (n,d) | n <- front' ]

flood g inits = go g dist0 0 inits
    where dist0 = M.fromList [(i,0) | i<-inits]

solve1 g = fst $ maximumBy (comparing snd) $ M.assocs dist
    where cs = corners g
          dist = flood g cs

main = do
  g <- parse <$> readFile "Day06.input"
  print $ solve1 g
