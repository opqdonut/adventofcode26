module Day03 where

import Data.Function
import Data.List
import qualified Data.Set as S

parse :: String -> S.Set (Int,Int)
parse s = S.fromList [(x,y) | (x,l) <- zip [0..] ls, (y,'#') <- zip [0..] l]
    where ls = lines s

-- (x0,y0) is left (top) corner of square, (x1,y1) is counterclockwise from it.
-- Check the other two corners. This avoids double-counting (or quadruple-counting) squares.
--
--  0.x    ..x.
--  ...    0...
--  1.x    ...x
--         .1..
square :: S.Set (Int,Int) -> (Int,Int) -> (Int,Int) -> Bool
square trees (x0,y0) (x1,y1) = dy>0 && dx>=0 && all (`S.member`trees) [(x0,y0),(x1,y1),(x0+dy,y0-dx),(x1+dy,y1-dx)]
    where dx = x1-x0
          dy = y1-y0

countColumn :: S.Set (Int,Int) -> [(Int,Int)] -> Int
countColumn trees col = length [() | (t:ts) <- tails col, t' <- ts
                                   , square trees t t']

countSquares :: S.Set (Int,Int) -> Int
countSquares trees = sum $ map (countColumn trees) cols
    where cols = groupBy ((==)`on`fst) (S.elems trees)

solve1 = countSquares

countSquaresAnyOrientation :: S.Set (Int,Int) -> Int
countSquaresAnyOrientation trees = length [() | t <- S.elems trees, t' <- S.elems trees
                                          , square trees t t']

solve2 = countSquaresAnyOrientation

main = do
  trees <- parse <$> readFile "Day03.input"
  print $ solve1 trees -- 320
  print $ solve2 trees -- 1263
