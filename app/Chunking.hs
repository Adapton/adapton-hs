module Chunking (grid, rename, scoped) where
import Adapton
import Symbol
import Control.Monad
import Data.Char (digitToInt)
import qualified Data.IntMap.Strict as M

-- Each edit updates the affected chunks before a single left-to-right demand.
data Input = Tag Int | Def Int String [(Int,Int)] deriving (Eq,Show)
type Result = (Int,Int,[Int])

rename :: Int -> ([String],[Int]) -> A [[Int]]
rename k (terms,edits) = loop "rename" k (map state spellings)
  where
    spellings = scanl change [1..length terms] (zip edits [length terms+1..])
    change ns (i,n) = take i ns ++ [n] ++ drop (i+1) ns
    state ns = zipWith (\n s -> Def n s (uses ns s)) ns terms
    uses ns s = case break (=='.') s of
      (a,'.':b) -> [(i,ns!!i) | i <- map read [a,b]]
      _ -> []

scoped :: Int -> [String] -> A [[Int]]
scoped k = loop "scope" k . map (map (Tag . digitToInt))

loop :: String -> Int -> [[Input]] -> A [[Int]]
loop name k states = do
  initial <- cell (call name "init") (0,0,if name=="scope" then replicate 4 0 else [])
  let size = length (head states)
      sym i = "slot" ++ show i
      slot i = cellAt (call name (sym i ++ "-value")) :: Cell Result
      operand (i,n) = do
        (actual,code,_) <- get (slot i)
        when (actual /= n) (error "stale spelling")
        pure (fromEnum (code>=100))
      step i (Def n s uses) = do
        code <- memo (sym i ++ "-check") (s,uses) $ \(term,args) ->
          if null args then pure (if term=="F" then 100 else 0)
          else sum <$> mapM operand args
        put (slot i) (n,code,[])
      step i (Tag t) = do
        (target,ty,_) <- get (if i==0 then initial else slot (i-1))
        let cost = fromEnum (ty/=1)
            (x,y) = case t of
              1 -> (1,1)
              2 -> (2,1)
              3 -> (2,2)
              5 -> (3,1)
              _ -> (target,ty)
            code = case t of
              3 -> 100
              4 -> 2*cost
              5 -> cost
              6 -> if target==0 then 301 else (ty-1)*100
              _ -> 0
        put (slot i) (x,y,[t,if t `elem` [4,5,6] then target else 0,if t==4 then target else 0,code])
      starts = 0:[i | i <- [1..size-1], boundary k (sym i)]
      ranges = zip starts (tail starts ++ [size])
      install xs (a,b) = thunk (call name (sym a ++ "-step")) (a,take (b-a) (drop a xs)) $
        \(i,items) -> zipWithM_ step [i..] items
      tree [] = pure Nothing
      tree items = do
        let best = maximum (map (level . fst) items)
            (ls,rest) = break ((==best) . level . fst) items
            (s,body) = head rest
            rs = tail rest
        left <- tree ls
        right <- tree rs
        Just <$> thunk (call name (s ++ "-node")) (left,body,right)
          (\(l,m,r) -> mapM_ force l >> force m >> mapM_ force r)
      observe :: Int -> Input -> A [Int]
      observe i item = do
        (n,code,witness) <- get (slot i)
        pure $ case item of
          Tag _ -> witness
          Def _ _ refs -> [n] ++ take 2 (map snd refs ++ [0,0]) ++ [code]
  bodies <- mapM (install (head states)) ranges
  root <- tree (zip (map sym starts) bodies)
  forM (zip (head states:states) states) $ \(old,new) -> do
    void $ foldM (\xs (i,item) -> if xs!!i == item then pure xs else do
      let ys = take i xs ++ [item] ++ drop (i+1) xs
      void $ install ys (last (takeWhile ((<=i) . fst) ranges))
      pure ys) old (zip [0..] new)
    mapM_ force root
    void $ get (slot (size-1))
    concat <$> zipWithM observe [0..] new

-- The portable grid tape supplies programs. All reads, writes and demands
-- go through this implementation's graph, including repair on re-demand.
data V = N Int | P V V | R (Cell V) deriving (Eq,Show)

execute :: [String] -> A V
execute (_:result:ops) = go M.empty ops
  where
    go regs [] = pure (regs M.! read result)
    go regs (op:args) = do
      let reg i = regs M.! read (args!!i)
          num (N x) = x
          num _ = error "expected number"
          ref (R c) = c
          ref _ = error "expected cell"
          proj f (P a b) = f a b
          proj _ _ = error "expected pair"
          emit n v = go (M.insert (M.size regs) v regs) (drop n args)
      case op of
        "N" -> emit 1 (N (read (head args)))
        "P" -> emit 2 (P (reg 0) (reg 1))
        "F" -> emit 1 (proj const (reg 0))
        "S" -> emit 1 (proj (flip const) (reg 0))
        "C" -> emit 4 (if reg 0 == reg 1 then reg 2 else reg 3)
        "A" -> emit 2 (N (num (reg 0)+num (reg 1)))
        "G" -> get (ref (reg 0)) >>= emit 1
        "R" -> emit 1 (R (cellAt (head args)))
        "W" -> cell (head args) (reg 1) >>= emit 2 . R
        _ -> error op
execute _ = error "malformed grid instruction"

grid :: String -> A [[Int]]
grid tape = reverse . snd <$> foldM step (M.empty,[]) (map words (lines tape))
  where
    flatten (N 0) = []
    flatten (P (N x) xs) = x:flatten xs
    flatten _ = error "invalid output"
    step state ("I":ops) = execute ("I":ops) >> pure state
    step (chunks,rows) ("D":ids) = do
      values <- mapM (\i -> force (chunks M.! read i)) ids
      pure (chunks,concatMap flatten values:rows)
    step (chunks,rows) line@(tag:_) = do
      c <- thunk ("chunk"++tag) line execute
      pure (M.insert (read tag) c chunks,rows)
    step _ [] = error "empty instruction"
