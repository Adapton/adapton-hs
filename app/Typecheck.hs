{-# LANGUAGE LambdaCase #-}
module Typecheck (typeExperiment) where
import Adapton
import Symbol
import Data.Bits (testBit)
import Data.List (nub)
import Control.Monad (forM)
import qualified Data.Map.Strict as M

data Ty = TInt | TFloat | TBool | Unknown deriving (Eq,Show,Enum)
data Expr = Lit Int | Real Double | Var String | Add Expr Expr deriving (Eq,Show)
data Trie = Branch Root Root | Bucket (M.Map String Ty) deriving (Eq,Show)
type Root = Cell Trie

empty :: Int -> A Root
empty depth = go "/" depth where
  go path 0 = cell (call "ctx" path) (Bucket M.empty)
  go path d = do
    r <- go (path++"1") (d-1)
    l <- go (path++"0") (d-1)
    cell (call "ctx" path) (Branch l r)

-- Path-copy only the branch for the new binding. Other versions share
-- their subtrees via stable cell names.
insert :: String -> Ty -> Root -> A Root
insert x ty = go "/" 0 where
  go path i t = do
    node <- get t >>= \case
      Bucket m -> pure (Bucket (M.insert x ty m))
      Branch l r | testBit (hash x) i -> Branch l <$> go (path++"1") (i+1) r
                 | otherwise -> flip Branch r <$> go (path++"0") (i+1) l
    cell (call ("ctx-"++x) path) node

findTy :: Int -> Root -> String -> A (Maybe Ty)
findTy depth root x = go 0 root where
  go i t | i==depth = getAt ("key "++x) binding t
         | otherwise = let right = testBit (hash x) i
                       in getAt (if right then "right" else "left") (child right) t >>= go (i+1)
  binding (Bucket m) = M.lookup x m
  binding _ = error "expected bucket"
  child b (Branch l r) = if b then r else l
  child _ _ = error "expected branch"

check :: Int -> (Root,Expr) -> A (Ty,Int)
check depth (root,expr) = do
  let names = nub (vars expr)
  types <- mapM (findTy depth root) names
  pure (infer (zip names types) expr)
  where
    vars (Var x) = [x]
    vars (Add x y) = vars x ++ vars y
    vars _ = []
    infer _ (Lit _) = (TInt,0)
    infer _ (Real _) = (TFloat,0)
    infer env (Var x) = case lookup x env of
      Just (Just t) -> (t,0)
      _ -> (Unknown,1)
    infer env (Add a b) = (TInt,errors a + errors b) where
      errors e = let (t,n) = infer env e in n + fromEnum (t==TFloat || t==TBool)

type Step = (String,Expr,Cell Root,Cell Root)
step :: Int -> Step -> A ()
step depth (x,e,before,dest) = do
  prev <- get before
  (ty,errs) <- memo ("check-"++x) (prev,e) (check depth)
  put (cellAt (call "errors" x)) errs
  insert x ty prev >>= put dest

-- Level-ordered loop with explicit destinations between successive chunks.
loopTree :: [(String,Thunk ())] -> A (Maybe (Thunk ()))
loopTree [] = pure Nothing
loopTree xs = do
  let top = maximum (map (level . fst) xs)
      (ls,rest) = break ((==top) . level . fst) xs
      ((s,t),rs) = case rest of y:ys -> (y,ys); [] -> error "missing split"
  l <- loopTree ls
  r <- loopTree rs
  Just <$> thunk (call "defs" (s++"-node")) (l,t,r) (\(a,b,c) -> mapM_ force a >> force b >> mapM_ force c)

typeExperiment :: Int -> Int -> [(Int,String)] -> A [[Int]]
typeExperiment n k edits = do
  let depth = head [d | d<-[0..],2^d >= n]
      defs = concat [[("a"++show i,Lit i),("b"++show i,Add (Var ("a"++show i))
               (if i==0 then Lit 0 else Var ("b"++show (i-1))))] | i<-[0..n-1]]
      names = map fst defs
      dests :: [Cell Root]
      dests = [cellAt (call "defs" ("def-"++x++"-value"))| x<-names]
      chunk [] = []
      chunk (a:as) = let (bs,cs) = break (boundary k . symbol) as in (a:bs):chunk cs
      symbol (x,_,_,_) = "def-"++x
      make ss = do
        let s = symbol (head ss)
        t <- thunk (call "defs" (s++"-step")) ss (mapM_ (step depth))
        pure (s,t)
  start <- empty depth >>= cell "defs(init)"
  let steps = zipWith3 (\(x,e) a b -> (x,e,a,b)) defs (start:dests) dests
  root <- mapM make (chunk steps) >>= loopTree
  let observe = do
        mapM_ force root
        _ <- get (last dests)
        ctx <- get (last dests)
        forM names $ \x -> do
          t <- findTy depth ctx x
          errs <- get (cellAt (call "errors" x))
          pure (100 * fromEnum (maybe Unknown id t) + errs)
      loop _ [] = pure []
      loop ss ((i,kind):rest) = do
        let e = case kind of
              "same" -> Add (Lit i) (Lit 1000)
              "new" -> Real 1.5
              "orig" -> Lit i
              _ -> error kind
            name = "a"++show i
            updated = [(x,if x==name then e else old,a,b)|(x,old,a,b)<-ss]
        _ <- make (head [cs|cs<-chunk updated,any (\(x,_,_,_)->x==name) cs])
        row <- observe
        (row:) <$> loop updated rest
  first <- observe
  (first:) <$> loop steps edits
