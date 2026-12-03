module Day03 where

import Data.Ord
import Data.Function
import Data.List
import qualified Data.Set as S

parse :: String -> S.Set (Int,Int)
parse s = S.fromList [(x,y) | (x,l) <- zip [0..] ls, (y,'#') <- zip [0..] l]
    where ls = lines s

square :: S.Set (Int,Int) -> Int -> (Int,Int) -> Bool
square trees size (x,y) = all (`S.member`trees) [(x,y),(x+size,y),(x,y+size),(x+size,y+size)]

countColumn :: S.Set (Int,Int) -> [(Int,Int)] -> Int
countColumn trees col = length [() | ((x0,y0):ts) <- tails col, (x1,y1) <- ts
                                   , square trees (y1-y0) (x0,y0)]

countSquares :: S.Set (Int,Int) -> Int
countSquares trees = sum $ map (countColumn trees) cols
    where cols = groupBy ((==)`on`fst) (S.elems trees)

solve1 = countSquares

main = do
  trees <- parse <$> readFile "Day03.input"
  print $ solve1 trees
