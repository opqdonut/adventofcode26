module Day07 where

import qualified Data.Map as M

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

tryResolve :: M.Map String (Int,Int) -> String -> Instruction -> Maybe (M.Map String (Int,Int))
tryResolve known t (At c) = Just $ M.insert t c known
tryResolve known t (Delta r d)
    = case (known M.!? t, known M.!? r)
      of (Just tc, _) -> Just $ M.insert r (tc .- d) known
         (_, Just rc) -> Just $ M.insert t (rc .+ d) known
         _            -> Nothing
tryResolve known t (Between a b)
    = case (known M.!? t, known M.!? a, known M.!? b)
      of (_, Just ac, Just bc) -> Just $ M.insert t (mid ac bc) known
         (Just tc, Just ac, _) -> Just $ M.insert t (tc .+ (tc .- ac)) known
         (Just tc, _, Just bc) -> Just $ M.insert t (tc .+ (tc .- bc)) known
         _                     ->  Nothing

tryResolveAll (known,[]) = (known,[])
tryResolveAll (known,((t,i):is)) = case tryResolve known t i of
                                     Just known' -> tryResolveAll (known',is)
                                     Nothing -> let (known',left) = tryResolveAll (known,is)
                                                in (known',(t,i):left)

resolveIterative instrs = go (M.empty,instrs)
    where go (known,[]) = known
          go x = go (tryResolveAll x)

solve2 instrs = resolveIterative instrs M.! "X"

main = do
  i <- input
  print $ solve1 i
  print $ solve2 i
