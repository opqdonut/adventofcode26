module Day04 where

import Data.List

allEqual [] = True
allEqual (x:xs) = all (==x) xs

compatible = allEqual . filter (/='?')

cycled :: Int -> [a] -> [[a]]
cycled _ [] = []
cycled n xs = take n xs : cycled n (drop n xs)

printable n str = all compatible $ transpose $ cycled n str

minPrint str = head [n | n <- [1..], printable n str]

solve1 = sum . map minPrint

solve2 = minPrint . concat

main = do
  strs <- lines <$> readFile "Day04.input"
  print $ solve1 strs
  print $ solve2 strs
