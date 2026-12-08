module Day08 where

seed = "spwrnjck"
passStart = 1680
passLength = 16

suffix s n = reverse (take n $ drop (n-1) $ s)

tieTheKnot s = out
    where out = concat (s:map (suffix out) [1..])

solve1 = take passLength $ drop (passStart-1) $ tieTheKnot seed

main = do
  print $ solve1
