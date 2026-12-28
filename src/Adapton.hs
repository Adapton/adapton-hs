{-# LANGUAGE RoleAnnotations, ScopedTypeVariables, ExistentialQuantification, ConstraintKinds, GeneralizedNewtypeDeriving #-}
-- | Explicit demand. Each run owns an isolated graph, including the name supply.
module Adapton (A, Mode(..), run, Cell, cellAt, bump, Thunk, cell, put, get, getAt, peek,
                thunk, force, memo, within, timed, call, countsV8, resetStats,
                Group, Observer, group, observe, stabilize, release, value, checkpoint) where

import Control.Monad (when,foldM,forM_)
import Control.Monad.State.Strict hiding (get,put)
import Data.Typeable
import Data.List (intercalate)
import Data.Maybe
import Data.Char (ord)
import Numeric (showHex)
import qualified Data.Map.Strict as M
import qualified Data.IntMap.Strict as I

type Name = String
type Id = (Name,Int)
type Value a = (Typeable a, Eq a, Show a)
type role Cell nominal
newtype Cell a = Cell Name deriving (Eq,Show)
type role Thunk nominal
newtype Thunk a = Thunk Name deriving (Eq,Show)

-- Only the heterogeneous graph needs existential packaging.
data Box = forall a. Value a => Box a
instance Eq Box where Box a == Box b = cast a == Just b
instance Show Box where show (Box a) = show a
unbox :: Typeable a => Box -> a
unbox (Box a) = fromMaybe (error "inconsistent type for graph name") (cast a)

data Node = Val Box | Susp TypeRep Box Name (A Box) (Maybe (Int,Box)) [Int]
data Action = Alloc Box | ReadPart String (Box -> Box) Box | Demand (Maybe Box)
data Edge = Edge { source :: Id, target :: Id, action :: Action,
                   interval :: (Int,Int), dirty :: Bool }
data Mode = History | Performance | Timing deriving Eq
data Graph = Graph
  { mode :: Mode, clock :: !Int, serial :: !Int, scope :: Name,
    nodes :: M.Map Name (Int,Node), edges :: I.IntMap Edge,
    readers :: M.Map Name [Int], frames :: [(Id,[Int])],
    counts :: ![Int], events :: [String], versions :: [String], changes :: [String], nextHandle :: !Int, live :: I.IntMap (Int,A ()),
    pendingRoot :: Maybe Name, captures :: [String],
    baselines :: M.Map Name (Int,M.Map Name (Id,Maybe Box)) }
newtype A a = A (State Graph a) deriving (Functor,Applicative,Monad,MonadState Graph)

run :: Mode -> A a -> (a,String)
run m (A program) = (a,obj $ [("events",arr $ reverse $ events g),
                            ("nodes",arr $ reverse $ versions g),
                            ("edges",arr $ reverse $ changes g)] ++ [("checkpoints",arr (reverse (captures g))) | not (null (captures g))])
  where (a,g) = runState program (Graph m 0 1001 "" M.empty I.empty M.empty [] (replicate 10 0) [] [] [] 0 I.empty Nothing [] M.empty)

call :: Name -> Name -> Name
call "" x = x
call s x = s ++ "(" ++ x ++ ")"
within :: Name -> A a -> A a
within s f = do
  old <- gets scope
  modify' $ \g -> g{scope=call old s}
  a <- f
  modify' $ \g -> g{scope=old}
  pure a

tick :: A Int
tick = modify' (\g -> g{clock=clock g+1}) >> gets clock
count :: Int -> A ()
count i = modify' $ \g ->
  if mode g == Timing then g else
    let xs = zipWith (\j n -> if j==i then n+1 else n) [0..] (counts g)
    in sum xs `seq` g{counts=xs}

-- Encode the three IntoJSON streams at the instant each item is recorded.
type Fields = [(String,String)]
q :: String -> String
q s = '"' : concatMap escape s ++ "\""
  where escape '"' = "\\\""
        escape '\\' = "\\\\"
        escape c | ord c < 32 = let h = showHex (ord c) "" in "\\u" ++ replicate (4-length h) '0' ++ h
                 | otherwise = [c]
arr :: [String] -> String
arr xs = "[" ++ intercalate "," xs ++ "]"
obj :: Fields -> String
obj xs = "{" ++ intercalate "," [q k ++ ":" ++ v | (k,v)<-xs] ++ "}"
space :: String -> String
space "" = "Here"
space x = x
nid :: Id -> String
nid (x,m) = arr [q (space x),q "Now",show m]
record :: (Graph -> String -> Graph) -> Fields -> A ()
record add fields = do
  m <- gets clock
  modify' $ \g -> if mode g == History then add g (obj (("metaTime",show m):fields)) else g
event :: String -> Fields -> A ()
event k fs = record (\g x -> g{events=x:events g}) (("type",q k):fs)
each :: String -> Int -> A ()
each k i = event k [("edgeId",show i)]
atNode :: String -> Id -> A ()
atNode k n = event k [("nodeId",nid n)]
timed :: String -> A a -> A a
timed label f = do
  before <- gets counts
  event "timeBegin" [("span",q label)]
  a <- f
  after <- gets counts
  event "timeEnd" [("span",q label),("counts",show (take 6 (zipWith (-) after before)))]
  pure a

key :: Node -> Box
key (Val v) = v
key (Susp _ k _ _ _ _) = k
install :: Id -> Node -> A ()
install n@(x,m) node = do
  modify' $ \g -> g{nodes=M.insert x (m,node) (nodes g)}
  let body = case node of
        Val v -> [("type",q "nonThunk"),("value",q (show v))]
        Susp _ k s _ r tr -> [("type",q "thunk"),("body",q (show k)),("space",q (space s)),
                            ("trace",show tr),("result",maybe "null" (\(t,v)->arr [show t,q (show v)]) r)]
  record (\g v -> g{versions=v:versions g}) [("nodeId",nid n),("node",obj body)]

save :: Int -> Edge -> A ()
save i e = do
  modify' $ \g -> g{edges=I.insert i e (edges g)}
  let (a,b) = interval e
      value v = ("value",q (show v))
      act = case action e of
        Alloc k -> [("type",q "put"),value k]
        ReadPart p _ v -> [("type",q "get"),value v] ++ [("projection",q p)|p/=""]
        Demand r -> [("type",q (maybe "forceBegin" (const "force") r)),("thunk",q (fst (target e)))] ++ maybe [] (pure . value) r
      body = [("source",nid (source e)),("target",nid (target e)),("action",obj act),
              ("metaTimes",if a==b then show a else show [a,b]),("status",q (if dirty e then "signaled" else "aligned"))]
  record (\g v -> g{changes=v:changes g}) [("edgeId",show i),("edge",obj body)]

link :: Id -> Action -> A Int
link dst act = do
  i <- gets serial
  m <- gets clock
  stack <- gets frames
  let (src,stack') = case stack of
        [] -> (("",0),[])
        (n,tr):rest -> (n,(n,i:tr):rest)
  modify' $ \g -> g{serial=i+1,frames=stack',readers=M.insertWith (++) (fst dst) [i] (readers g)}
  save i (Edge src dst act (m,m) False)
  pure i

edge :: Int -> A Edge
edge i = gets ((I.! i) . edges)
lookupNode :: Name -> A (Int,Node)
lookupNode x = gets ((M.! x) . nodes)
incoming :: Name -> A [Int]
incoming x = gets (reverse . M.findWithDefault [] x . readers)
mark :: Bool -> Int -> A ()
mark b i = do
  e <- edge i
  when (source e /= ("",0)) (count (if b then 6 else 7))
  each (if b then "edgeSignaled" else "edgeAligned") i
  save i e{dirty=b}

-- Readers are signaled in insertion order. Propagate through force edges
-- using a LIFO work list, without executing any thunk during invalidation.
signal :: Id -> Node -> A ()
signal n@(x,_) new = do
  ids <- incoming x
  let observed e = case action e of Alloc _ -> source e /= ("",0); _ -> True
      changed e = case action e of
        Demand _ -> True
        Alloc k -> observed e && k /= key new
        ReadPart _ p v -> case new of Val w -> p w /= v; _ -> True
      visit direct work i = do
        e <- edge i
        let follow = case action e of Demand _ -> True; _ -> direct && changed e
        if dirty e || not follow then pure work else do
          mark True i
          pure ([fst (source e)|source e /= ("",0)] ++ work)
      loop [] = pure ()
      loop (y:ys) = incoming y >>= foldM (visit False) ys >>= loop
  es <- mapM edge ids
  when (any observed es) $ do
    atNode "signalingBegin" n
    foldM (visit True) [] ids >>= loop
    atNode "signalingEnd" n

-- Top-level observations have no dependent computation to invalidate.
-- Keep their edges only when the user requests a history.
tracking :: A Bool
tracking = gets (\g -> mode g == History || not (null (frames g)))

checkAllocation :: Name -> Node -> A ()
checkAllocation x node = do
  active <- gets (map fst . frames)
  when (any ((==x) . fst) active) (error ("replacing active thunk " ++ x))
  when (not (null active)) $ do
    ids <- incoming x
    forM_ ids $ \i -> do
      e <- edge i
      case action e of
        Alloc k | source e `elem` active && k /= key node ->
          error ("conflicting allocation in active evaluation: " ++ x)
        _ -> pure ()

allocate :: Name -> Node -> A ()
allocate x node = do
  m <- tick
  old <- gets (M.lookup x . nodes)
  track <- tracking
  -- A name may be reused across edits, but must keep its kind and result type.
  let compatible (Val (Box a)) (Val (Box b)) = typeOf a == typeOf b
      compatible (Susp a _ _ _ _ _) (Susp b _ _ _ _ _) = a == b
      compatible _ _ = False
      same (Val v) (Val w) = v==w
      same (Susp _ k _ _ _ _) (Susp _ l _ _ _ _) = k==l
      same _ _ = False
      add t = when track (link (x,t) (Alloc (key node)) >>= each "addEdge")
  case old of
    Just (_,o) | not (compatible o node) -> error ("incompatible binding for " ++ x)
    Just (v,o) | same o node -> add v
    _ -> do
      when (isJust old) (checkAllocation x node)
      logging <- gets ((==History) . mode)
      case old of
        Just (_,Susp _ _ _ _ _ tr) | not logging -> mapM_ unlink tr
        _ -> pure ()
      install (x,m) node
      atNode "addNode" (x,m)
      add m
      when (isJust old) (signal (x,m) node)
  count 0

cell :: Value a => Name -> a -> A (Cell a)
cell s a = do
  x <- gets (flip call s . scope)
  put (Cell x) a
  pure (Cell x)
put :: Value a => Cell a -> a -> A ()
put (Cell x) = allocate x . Val . Box
peek :: Typeable a => Cell a -> A a
peek (Cell x) = do
  (_,o) <- lookupNode x
  case o of Val v -> pure (unbox v); _ -> error ("expected cell "++x)
get :: Value a => Cell a -> A a
get = getAt "" id
getAt :: (Typeable a, Value b) => String -> (a -> b) -> Cell a -> A b
getAt label p c@(Cell x) = do
  m <- tick
  v <- p <$> peek c
  track <- tracking
  when track (link (x,m) (ReadPart label (Box . p . unbox) (Box v)) >>= each "addEdge")
  count 1
  pure v

-- The key includes the code label and all captured inputs. Equality of
-- keys is the caller's assertion that the two bodies are interchangeable.
thunk :: forall k a. (Value k,Value a) => Name -> k -> (k -> A a) -> A (Thunk a)
thunk s k f = do
  sp <- gets scope
  let x = call sp s
  allocate x (Susp (typeRep (Proxy :: Proxy a)) (Box k) sp (Box <$> f k) Nothing [])
  pure (Thunk x)
memo :: (Value k,Value a) => Name -> k -> (k -> A a) -> A a
memo x k f = thunk x k f >>= force
force :: Typeable a => Thunk a -> A a
force (Thunk x) = do
  v <- demand x Nothing
  count 2
  modify' $ \g -> if mode g == History && null (frames g) then g{pendingRoot=Just x} else g
  pure (unbox v)

stale :: [Int] -> A Bool
stale tr = or <$> mapM (fmap dirty . edge) tr

-- Repair reuses the original demand edge. Compare with the observation
-- saved before recursive repair updates that edge.
repair :: [Int] -> A Bool
repair tr = walk tr where
  walk [] = do
    again <- stale tr
    if again then walk tr else pure True
  walk (i:is) = do
    e <- edge i
    if not (dirty e) then walk is else do
      count 9
      let x = fst (target e)
      (_,node) <- lookupNode x
      ok <- case (action e,node) of
        (Alloc k,_) -> pure (key node == k)
        (ReadPart _ p v,Val w) -> pure (p w == v)
        (Demand (Just v),Susp {}) -> do
          w <- demand x (Just i)
          (_,now) <- lookupNode x
          case now of Susp _ _ _ _ _ ts | v==w -> not <$> stale ts; _ -> pure False
        _ -> pure False
      if ok then mark False i >> walk is else pure False

unlink :: Int -> A ()
unlink i = do
  e <- edge i
  modify' $ \g -> g{edges=I.delete i (edges g),readers=M.adjust (filter (/=i)) (fst (target e)) (readers g)}
  each "removeEdge" i

demand :: Name -> Maybe Int -> A Box
demand x reuse = do
  m <- tick
  (v,node) <- lookupNode x
  case node of
    Val _ -> error ("expected thunk "++x)
    Susp resultType k sp body cached tr -> do
      track <- tracking
      let attached = track || isJust reuse
      i <- if attached then maybe (link (x,m) (Demand (snd <$> cached))) pure reuse else pure 0
      when (isNothing reuse && isNothing cached) (each "addEdge" i)
      event "forceBegin" [("edgeId",show i),maybe ("cacheMiss","true") (\(t,_) -> ("cacheHit",show t)) cached]
      let n = (x,v)
          evaluateAt ver = do
            start <- gets clock
            old <- gets scope
            stack <- gets frames
            when (any ((==x) . fst . fst) stack) (error ("cyclic demand "++x))
            modify' $ \g -> g{frames=((x,ver),[]):stack,scope=sp}
            result <- body
            end <- tick
            fs <- gets frames
            let (rev,rest) = case fs of (_,traced):rs -> (traced,rs); [] -> error "missing frame"
            modify' $ \g -> g{frames=rest,scope=old}
            let ts = reverse rev
            install (x,ver) (Susp resultType k sp body (Just (end,result)) ts)
            each "forceEnd" i
            when attached $ do
              e <- edge i
              d <- stale ts
              let updated = e{action=Demand (Just result),interval=(start,end),dirty=d}
              -- Signaling and completing the demand are two distinct snapshots.
              when d (each "edgeSignaled" i >> save i updated)
              each "updateEdge" i
              save i updated
            pure result
          finish outcome = event "repairEnd" [("nodeId",nid n),("outcome",q outcome)]
          reuseValue r = each "forceEnd" i >> count 5 >> pure r
      case cached of
        Nothing -> count 3 >> evaluateAt v
        Just (_,r) -> do
          d <- stale tr
          if not d then reuseValue r else do
            atNode "repairBegin" n
            ok <- repair tr
            if ok then count 8 >> finish "aligned" >> reuseValue r else do
              mapM_ unlink tr
              t <- tick
              install (x,t) (Susp resultType k sp body Nothing [])
              atNode "addNode" (x,t)
              finish "reevaluated"
              count 4
              evaluateAt t

cellAt :: Name -> Cell a
cellAt = Cell

-- Instrumentation writes a version without recording an allocation edge.
bump :: Name -> Int -> A ()
bump x amount = do
  m <- tick
  old <- gets (M.lookup x . nodes)
  let total = case old of
        Just (_,Val b) -> amount + unbox b
        Nothing -> amount
        _ -> error "counter name in use"
      node = Val (Box total)
  install (x,m) node
  atNode "pokeNode" (x,m)
  when (isJust old) (signal (x,m) node)

countsV8 :: A [Int]
countsV8 = gets counts

resetStats :: A ()
resetStats = modify' $ \g -> g{counts=replicate 10 0}

newtype Group = Group Int
data Observer a = Observer Int (A a)

freshHandle :: A Int
freshHandle = do
  i <- gets nextHandle
  modify' $ \g -> g{nextHandle=i+1}
  pure i

group :: A Group
group = Group <$> freshHandle

observe :: Typeable a => Group -> Thunk a -> A (Observer a)
observe (Group owner) t = do
  _ <- force t
  i <- freshHandle
  modify' $ \g -> g{live=I.insert i (owner,force t >> pure ()) (live g)}
  pure (Observer i (force t))

stabilize :: Group -> A ()
stabilize (Group owner) = do
  entries <- gets (I.elems . live)
  forM_ entries $ \(k,f) -> when (k == owner) f

release :: Observer a -> A ()
release (Observer i _) = modify' $ \g -> g{live=I.delete i (live g)}

value :: Typeable a => Observer a -> A (Maybe a)
value (Observer i t) = do
  active <- gets (I.member i . live)
  if active then Just <$> t else pure Nothing

checkpoint :: Thunk a -> A (Maybe String)
checkpoint (Thunk root) = do
  g <- gets id
  if mode g /= History then pure Nothing else do
    when (pendingRoot g /= Just root || not (null (frames g))) $
      error "expected last outer force"
    let previous = M.lookup root (baselines g)
        old = maybe M.empty snd previous
        sample x (t,node) = ((x,t),case node of
          Val v -> Just v
          Susp _ _ _ _ result _ -> snd <$> result)
        current = M.mapWithKey sample (nodes g)
        row (x,(after,v)) =
          let prior = M.lookup x old
              kind = case snd (nodes g M.! x) of Val _ -> "cell"; _ -> "result"
              relation = case (v,prior) of
                (Nothing,_) -> "unevaluated"
                (_,Nothing) -> "new"
                (_,Just (_,Nothing)) -> "unknown"
                (Just a,Just (_,Just b)) -> if a == b then "same" else "changed"
          in obj [("before",maybe "null" (nid . fst) prior),("after",nid after),
                  ("kind",q kind),("relation",q relation)]
        end = length (events g)
        cp = obj [("eventCount",show end),("root",nid (fst (current M.! root))),
                  ("previousEventCount",maybe "null" (show . fst) previous),
                  ("comparisons",arr (map row (M.toList current)))]
    modify' $ \s -> s{pendingRoot=Nothing,captures=cp:captures s,
                      baselines=M.insert root (end,current) (baselines s)}
    pure (Just cp)
