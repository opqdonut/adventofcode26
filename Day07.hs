module Day07 where

import qualified Data.Map as M
import Data.List
import Data.Ord

data Instruction = At (Int,Int)
                 | Delta String (Int,Int)
                 | Between String String
  deriving Show

parseLine :: String -> (String,Instruction)
parseLine s = case words s of
                [t,"is","at",c] -> (t,At $ read $ "("++c++")")
                [t,"is",c,"from",r] -> (t, Delta r $ read $ "(" ++ filter (/='+') c ++ ")")
                [t,"is","between",r,"and",r'] -> (t, Between r r')

parse = map parseLine . lines

input = parse <$> readFile "Day07.input"

(a,b) .+ (c,d) = (a+c,b+d)
(a,b) .- (c,d) = (a-c,b-d)
mid (a,b) (c,d) = ((a+c)`div`2,(b+d)`div`2)

resolveInstruction _resolve (At c) = c
resolveInstruction resolve (Delta t d) = resolve t .+ d
resolveInstruction resolve (Between a b) = mid (resolve a) (resolve b)

resolveMemo instrs = resolved
    where resolved = M.map (resolveInstruction resolve) (M.fromList instrs)
          resolve = (resolved M.!)

solve1 instrs = resolveMemo instrs M.! "SHOVEL"

-- Let's do Gaussian elimination on sparse matrices.
-- Columns are indexed by arbitrary strings. Coefficients are integers.
-- The constant term on each row is a coordinate (x,y).
-- This lets us represent all Instructions as equations.

data Row = Row (M.Map String Int) (Int,Int)
  deriving Show

instructionToRow :: (String,Instruction) -> Row
instructionToRow (s,At c) = Row (M.singleton s 1) c
instructionToRow (s,Delta r d) = Row (M.fromList [(s,1),(r,-1)]) d
instructionToRow (s,Between a b) = Row (M.fromList [(a,1),(b,1),(s,-2)]) (0,0)

(+++) :: Row -> Row -> Row
Row ca ra +++ Row cb rb = Row (M.filter (/=0) $ M.unionWith (+) ca cb) (ra .+ rb)

scale :: Int -> Row -> Row
scale n (Row c (rx,ry)) = Row (M.map (*n) c) (n*rx,n*ry)

(@) :: Row -> String -> Int
Row ca _ @ s = M.findWithDefault 0 s ca

-- Scales rb and subtracts ra from it so that (result@s)==0
eliminate :: String -> Row -> Row -> Row
eliminate s ra rb = scale nb rb +++ scale (negate na) ra
    where sa = ra @ s
          sb = rb @ s
          g = gcd sa sb
          nb = sa `div` g
          na = sb `div` g

pivot :: Row -> String
pivot (Row c _) = fst $ minimumBy (comparing snd) $ M.assocs c

-- Reduce matrix to rref form
gauss :: [Row] -> [Row]
gauss rs = gauss' [] rs

gauss' done [] = done
gauss' done (r:rs) = gauss' (r:done) $ map (eliminate (pivot r) r) rs

-- singletons are rows of form n*p=(x,y)
isSingleton :: Row -> Bool
isSingleton (Row c _) = M.size c == 1

-- convert a singleton to form 1*p=(x,y)
normalize :: Row -> Row
normalize r@(Row c (x,y)) =
    case M.assocs c of
      -- For some reason the input results in some non-integer solutions,
      -- presumably for irrelevant points. Add a guard and don't normalize these.
      [(s,n)] | mod x n == 0 && mod y n == 0 -> Row (M.singleton s 1) (x`div`n,y`div`n)
      _ -> r

-- Walk through result of gauss, finding all singletons, and eliminating them from the other rows.
-- Returns (singletons,nonsingletons)
solve rs = solve' [] [] rs

solve' done remainder [] = (done,remainder)
solve' done remainder (r:rs)
    | isSingleton r = solve' (r':done) remainder (map (eliminate (pivot r') r') rs)
    | otherwise = solve' done (r:remainder) rs
    where r' = normalize r

{-
Test case:

    b
   / \
  r-s-t
 /     \
a       c

a,c,s known, should be solvable
-}

testInstructions = [("r",Between "a" "b"),("t",Between "b" "c"),("s",Between "r" "t")
                   ,("a",At (0,0)),("c",At (10000,0)),("s",At (5000,2500))]
testRows = map instructionToRow testInstructions
testGaussed = gauss testRows
testSolved = solve testGaussed

-- The input is underdetermined: there are more variables than equations.
-- Keep banging on it until "X" falls out. Ignore the remainder that wasn't solved.

-- Gauss and solve, and repeat on the nonsingletons from solve
iterativeSolve done rs
    | null new = (done,rs)
    | otherwise = iterativeSolve (done ++ new) todo
    where (new,todo) = solve $ gauss rs

solve2 is = solution
    where rows = map instructionToRow is
          (done,remainder) = iterativeSolve [] rows
          solution = head [r | r <- done, r @ "X" /= 0]

main = do
  i <- input
  print $ solve1 i
  print $ solve2 i
