module Day01 where

import Data.List

main = do
  input <- parse <$> readFile "Day01.input"
  print $ part1 input
  print $ part2 input

parse :: String -> [Int]
parse = map read . lines

freqs = map count . group . sort
    where count xs = (length xs, head xs)

part1 = product . map snd . take 3 . reverse . sort . freqs

part2 = product . map snd . take 3 . sort . freqs
