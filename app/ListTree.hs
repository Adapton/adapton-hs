{-# LANGUAGE LambdaCase #-}
module ListTree (listExperiment) where
import Adapton
import Trees
import Symbol
import qualified Data.Map.Strict as M
import qualified Data.Set as S

type Link = Cell (List Int)
fromList :: (Int,Link) -> A (Maybe Ref)
fromList (k,h) = within "inputTree" $ get h >>= \case
  Nil -> pure Nothing
  Cons s v t -> do
    nil <- cell "(nilList)" (Nil :: List Int)
    (leaf,rest) <- chunk s v t
    Just . fst <$> grow (rest,leaf,maxBound,nil)
  where
    chunk s v t = do
      (vs,rest) <- readMore [(s,v)] t
      leaf <- cell (s++"-leaf") (Leaf s vs)
      pure (leaf,rest)
    readMore acc t = get t >>= \case
      Cons s v next | not (boundary k s) -> readMore ((s,v):acc) next
      _ -> pure (reverse acc,t)
    grow :: (Link,Ref,Int,Link) -> A (Ref,Link)
    grow (cursor,l,parent,nil) = get cursor >>= \case
      Nil -> pure (l,nil)
      Cons s v t | level s <= parent -> do
        (leaf,rest) <- chunk s v t
        (r,next) <- memo (s++"-rec1") (rest,leaf,level s,nil) grow
        f <- cell (s++"-binary") (Fork s l r)
        memo (s++"-rec2") (next,f,parent,nil) grow
      _ -> pure (l,cursor)

stream :: Maybe Int -> Thunk Stream -> Maybe Ref -> A Stream
stream _ _ Nothing = pure End
stream sorting nil (Just root) = go root where
  go t = get t >>= \case
    Leaf s xs -> case sorting of
      Just _ -> sortLeaf s xs nil
      Nothing -> pure (More s xs nil)
    node@(Fork s l r) -> memo s node $ \_ -> do
      a <- go l
      b <- go r
      case sorting of
        Just k -> within (call "cmerge" s) (merge k nil (a,0,b,0))
        Nothing -> within (call "append" s) (append a b)
  append End b = pure b
  append a@(More s xs next) b = do
    t <- thunk s (a,b) $ \_ -> force next >>= flip append b
    pure (More s xs t)

-- Remove the separator by joining its two subtrees in level order.
joinTrees :: Ref -> Ref -> Chunk -> A Ref
joinTrees l r suffix = do
  a <- get l
  b <- get r
  case (a,b) of
    (Leaf s xs,Leaf {}) -> put l (Leaf s (xs++suffix)) >> pure l
    (Fork s ll lr,_) | higher s b -> do
      t <- joinTrees lr r suffix
      put l (Fork s ll t)
      pure l
    (_,Fork s rl rr) -> do
      t <- joinTrees l rl suffix
      put r (Fork s t rr)
      pure r
    _ -> error "invalid join"
  where
    higher _ Leaf{} = True
    higher s (Fork y _ _) = level s >= level y

editTree :: Cell (Maybe Ref) -> Int -> String -> A ()
editTree root pos value = get root >>= mapM_ (walk []) where
  key = show (pos+1)
  removing = value=="remove"
  first t = get t >>= \case
    Leaf _ xs -> pure xs
    Fork _ l _ -> first l
  replace [] t = put root (Just t)
  replace ((p,s,l,r,left):_) t = put p (if left then Fork s t r else Fork s l t)
  walk path t = get t >>= \case
    Fork s l r | removing && key==s -> do
      xs <- first r
      joinTrees l r (drop 1 xs) >>= replace path
    Fork s l r -> do
      let left = pos+1 < read s
      walk ((t,s,l,r,left):path) (if left then l else r)
    Leaf s xs
      | not removing -> put t (Leaf s [(x,if x==key then read value else v)|(x,v)<-xs])
      | s/=key -> put t (Leaf s (filter ((/=key) . fst) xs))
      | otherwise -> case drop 1 xs of
          rest@((y,_):_) -> within "inputTree" (cell (y++"-leaf") (Leaf y rest)) >>= replace path
          [] -> case path of
            [] -> put root Nothing
            (_,_,_,r,_):up -> replace up r

listExperiment :: Bool -> Bool -> Int -> Int -> Int -> [(Int,String)] -> A [[Int]]
listExperiment sorting treeMode n k seed edits = do
  (h,links) <- build (randomInput n seed)
  nil <- thunk "(nilChunks)" () (const (pure End))
  tree <- thunk "InTree" (k,h) fromList
  root <- timed "inputTree" $ do
    t <- force tree
    if treeMode then Just <$> cell "treeRoot" t else pure Nothing
  out <- thunk "OutTree" (root,tree,nil) $ \_ -> within "outputTree" $
    maybe (force tree) get root >>= stream (if sorting then Just k else Nothing) nil >>= output
  first <- timed "outputTree" (force out) >>= values peek
  let link i = links M.! show (i+1)
      loop _ [] = pure []
      loop live ((p,v):rest) = do
        timed "edit" $ case root of
          Just r -> editTree r p v
          Nothing -> do
            let prev = maybe h link (S.lookupLT p live)
            if v=="remove" then get (link p) >>= put prev
              else put prev (Cons (show (p+1)) (read v) (link p))
        row <- timed "repair" (force out) >>= values peek
        (row:) <$> loop (if v=="remove" then S.delete p live else live) rest
  (first:) <$> loop (S.fromList [0..n-1]) edits
