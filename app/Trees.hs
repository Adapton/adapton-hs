{-# LANGUAGE LambdaCase #-}
module Trees where
import Adapton
import Symbol
import qualified Data.Typeable
import Data.List (sortOn,maximumBy)
import Data.Ord (comparing)
import Control.Monad (forM)
import qualified Data.Map.Strict as M

type Chunk = [(String,Int)]
data List a = Nil | Cons String a (Cell (List a)) deriving (Eq,Show)
data Stream = End | More String Chunk (Thunk Stream) deriving (Eq,Show)
data Tree = Leaf String Chunk | Fork String Ref Ref deriving (Eq,Show)
type Ref = Cell Tree

-- Allocate the link after each element in reverse order.
build :: (Show a,Eq a,Data.Typeable.Typeable a) => [(String,a)] -> A (Cell (List a),M.Map String (Cell (List a)))
build xs = within "inputList" $ do
  (l,links) <- go xs
  h <- cell "inputHead" l
  pure (h,M.fromList links)
  where
    go [] = pure (Nil,[])
    go ((s,v):ys) = do
      (tailList,cs) <- go ys
      c <- cell s tailList
      pure (Cons s v c,(s,c):cs)

output :: Stream -> A (Maybe Ref)
output End = pure Nothing
output (More s xs t) = do
  rest <- force t
  l <- cell (s++"-oelement") (Leaf s xs)
  Just . fst <$> grow (rest,l,maxBound)
  where
    grow :: (Stream,Ref,Int) -> A (Ref,Stream)
    grow (cur@(More y vs next),left,parent) | level y <= parent = do
      leaf <- cell (y++"-oelement") (Leaf y vs)
      (right,after) <- memo (y++"-orec1") (cur,leaf,level y) $ \(_,r,h) -> do
        z <- force next
        grow (z,r,h)
      f <- cell (y++"-obinary") (Fork y left right)
      memo (y++"-orec2") (after,f,parent) grow
    grow (cur,lft,_) = pure (lft,cur)

values :: (Ref -> A Tree) -> Maybe Ref -> A [Int]
values _ Nothing = pure []
values readTree (Just r) = walk r where
  walk t = readTree t >>= \case
    Leaf _ xs -> pure (map snd xs)
    Fork _ l right -> (++) <$> walk l <*> walk right

-- Lazy two-way merge. Retain the entire chunk and cursor in the key.
merge :: Int -> Thunk Stream -> (Stream,Int,Stream,Int) -> A Stream
merge k nil (a,i,b,j) = go [] a i b j where
  item (More _ xs _) p = xs !! p
  item End _ = error "empty merge cursor"
  advance (More _ xs t) p | p+1 < length xs = pure (More (fst (head xs)) xs t,p+1)
                          | otherwise = (\z -> (z,0)) <$> force t
  advance End _ = error "empty merge cursor"
  emit [] _ = pure End
  emit acc t = let xs = reverse acc in pure (More (fst (head xs)) xs t)
  go acc End _ End _ = bump "chunkMerged" (length acc) >> emit acc nil
  go acc x p y r = do
    let first = y==End || (x/=End && snd (item x p) <= snd (item y r))
        e = if first then item x p else item y r
    if not (null acc) && boundary k (fst e)
      then bump "chunkMerged" (length acc) >> thunk (fst e) (x,p,y,r) (merge k nil) >>= emit acc
      else if first then do
        (z,u) <- advance x p
        go (e:acc) z u y r
      else do
        (z,u) <- advance y r
        go (e:acc) x p z u

sortLeaf :: String -> Chunk -> Thunk Stream -> A Stream
sortLeaf s chunk nil = memo (call "chunkSort" s) (s,chunk,nil) $ \_ -> do
  bump "chunkElements" (length chunk)
  bump "chunks" 1
  pure (More s (sortOn snd chunk) nil)

balanced :: Int -> Thunk Stream -> List Chunk -> Int -> A Stream
balanced _ _ Nil _ = pure End
balanced k nil xs@(Cons s chunk next) n
  | n<=1 = if null chunk then pure End else sortLeaf s chunk nil
  | otherwise = do
      choices <- scanCuts 1 next
      let (cut,best,ys) = maximumBy (comparing (level . firstOf)) choices
      l <- memo (call cut "CL") (xs,best) (uncurry (balanced k nil))
      r <- memo (call cut "CR") (ys,n,best) (\(zs,total,left) -> balanced k nil zs (total-left))
      within (call "cmerge" cut) (merge k nil (l,0,r,0))
  where
    firstOf (x,_,_) = x
    lo = max 1 (n `div` 3)
    scanCuts i c | i > n-lo = pure []
                 | otherwise = get c >>= \case
                     Nil -> pure []
                     ys@(Cons z _ rest) -> ([(z,i,ys)|i>=lo] ++) <$> scanCuts (i+1) rest

sortExperiment :: Int -> Int -> Int -> Int -> [Int] -> A [[Int]]
sortExperiment n k seed extra removals = do
  _ <- cell "levelTree(stickyLevel)" ((k+extra)*262144)
  (h,_) <- build (chunks (concatMap expand (randomInput n seed)))
  sorted <- within "mergeSort" $ do
    nil <- thunk "(nilChunks)" () (const (pure End))
    thunk "balancedChunkResult" (h,k,nil) $ \_ -> do
      xs <- get h
      size xs >>= balanced k nil xs
  out <- thunk "OutTree" sorted $ \t -> within "outputTree" (force t >>= output)
  let observe = force out >>= values get
  first <- observe
  rest <- forM removals $ \p -> remove (stickyName (show (p+1))) Nothing h >> observe
  pure (first:rest)
  where
    sticky = boundary (k+extra)
    stickyName s | sticky s = head [x | i<-[1::Int ..],let x = call s (show i),not (sticky x)]
                 | otherwise = s
    expand e@(s,v) = e : [(stickyName s,v)|sticky s]
    chunks [] = []
    chunks (e@(s,_):xs) | sticky s = (s,[]):chunks xs
                        | otherwise = let (ys,zs) = span (not . boundary k . fst) xs in (s,e:ys):chunks zs
    size Nil = pure 0
    size (Cons _ _ c) = (1+) <$> (get c >>= size)
    replace c vs = get c >>= \case
      Cons s _ t -> put c (Cons s vs t)
      Nil -> pure ()
    dropCell c = get c >>= \case
      Cons _ _ t -> get t >>= put c
      Nil -> pure ()
    remove target prev c = get c >>= \case
      Nil -> pure ()
      Cons s xs t
        | s==target -> do
            let rest = drop 1 xs
                alone = case rest of [] -> dropCell c; (u,_):_ -> put c (Cons u rest t)
            case prev of
              Nothing -> alone
              Just pc -> get pc >>= \case
                Cons u _ _ | not (sticky u) -> get pc >>= \case
                  Cons _ vs _ -> replace pc (vs++rest) >> dropCell c
                  Nil -> error "missing predecessor"
                _ -> alone
        | any ((==target) . fst) xs -> replace c (filter ((/=target) . fst) xs)
        | otherwise -> get c >> remove target (Just c) t
