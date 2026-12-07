module Day07 where

import qualified Data.Map as M
import Data.List
import Data.Ord
import Debug.Trace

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

-- Let's do Gaussian elimination on sparse matrices over the (Int,Int) ring

data Row = Row (M.Map String Int) (Int,Int)
  deriving Show

Row ca ra +++ Row cb rb = Row (M.filter (/=0) $ M.unionWith (+) ca cb) (ra .+ rb)

scale n (Row c (rx,ry)) = Row (M.map (*n) c) (n*rx,n*ry)

Row ca _ @ s = M.findWithDefault 0 s ca

eliminate s ra rb = scale nb rb +++ scale (negate na) ra
    where sa = ra @ s
          sb = rb @ s
          g = gcd sa sb
          nb = sa `div` g
          na = sb `div` g

pivot (Row c _) = fst $ minimumBy (comparing snd) $ M.assocs c

gauss done [] = done
gauss done (r:rs) = gauss (r:done) {-$ trace ("Eliminate: "++pivot r)-} $ map (eliminate (pivot r) r) rs

instructionToRow (s,At c) = Row (M.singleton s 1) c
instructionToRow (s,Delta r d) = Row (M.fromList [(s,1),(r,-1)]) d
instructionToRow (s,Between a b) = Row (M.fromList [(a,1),(b,1),(s,-2)]) (0,0)

normalize r@(Row c (x,y)) = case M.assocs c of
                              [(s,n)]
                                  | mod x n == 0 && mod y n == 0 -> Row (M.singleton s 1) (x`div`n,y`div`n)
                              _ -> r -- error ("Normalize " ++ show r)

isSingleton (Row c _) = M.size c == 1

solve [] = []
solve (r:rs)
    | isSingleton r = r' : solve (map (eliminate (pivot r') r') rs)
    | all (not.isSingleton) rs = r:rs
    | otherwise = solve (rs++[r])
    where r' = normalize r

{-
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
testGaussed = gauss [] testRows
testSolved = solve testGaussed

iterativeSolve done rs
    | null singletons = (done,rs)
    | otherwise = iterativeSolve (done ++ singletons) todo
    where g = solve $ gauss [] rs
          (singletons,todo) = partition isSingleton g

solve2 is = solution
    where rows = map instructionToRow is
          (done,remainder) = iterativeSolve [] rows
          solution = head [r | r <- done, r @ "X" /= 0]

main = do
  i <- input
  print $ solve1 i
  print $ solve2 i
