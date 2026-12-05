module Day05 where

import Numeric
import Data.Char
import qualified Data.IntSet as S

data Button = Octal
            | Backspace
            | Append Int
            | Multiply Int
            | Divide Int
            | Replace Int Int

press' :: Button -> Int -> Int
press' Octal i = read $ showOct i ""
press' Backspace i = i `div` 10
press' (Append d) i = i*10 + d
press' (Multiply d) i = i*d
press' (Divide d) i = i `div` d
press' (Replace a b) i = read $ map rpl $ show i
    where rpl c | digitToInt c == a = intToDigit b
                | otherwise = c

press b i | i' > 9999 = i
          | otherwise = i'
    where i' = press' b i

buttons = [Octal, Backspace, Replace 0 2, Multiply 7, Append 9, Divide 2, Append 8, Replace 1 9, Multiply 5]

step set = S.fromList [press b i | b<-buttons, i<-S.elems set]

solve1 = sum $ S.elems $ iterate expand (S.singleton 0) !! 3
    where expand s = s `S.union` step s

findAll set
    | next == set = set
    | otherwise = findAll next
    where next = set `S.union` step set

solve2 = sum $ S.elems $ findAll (S.singleton 0)

main = do
  print $ solve1
  print $ solve2
