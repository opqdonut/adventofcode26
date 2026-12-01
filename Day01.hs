module Day01 where

import Data.List

main = readFile "day01.input" >>= print . solve . parse

parse :: String -> [Int]
parse = map read . lines

solve = product . take 3 . reverse . sort
