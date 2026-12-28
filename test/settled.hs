import Adapton
import Data.List (sort)
import qualified Data.Map.Strict as M
import System.Environment (getArgs)

type Roots = M.Map String (Thunk [Int])

task :: Roots -> [String] -> A [Int]
task ts op = case op of
  ["bad",tag] -> do
    flag <- get (cellAt "guard") :: A [Int]
    if flag == [0] then error ("root-failure-" ++ tag) else pure flag
  ["panel",x] -> demand x >> get (cellAt "published")
  ["checker",size] -> do
    let step codes stack t
          | t > 0 = (codes !! (t-1) `div` 100,0):stack
          | t >= -2 = (-t-1,0):stack
          | otherwise = case stack of
              (b,eb):(a,ea):(c,ec):xs | t == -5 ->
                (a,ea+eb+ec+fromEnum (c/=2)+fromEnum (a/=b)):xs
              (b,eb):(a,ea):xs ->
                (if t == -4 then 2 else 0,ea+eb+fromEnum (a/=0)+fromEnum (b/=0)):xs
              _ -> error "bad expression"
        loop codes j
          | j == read size = pure codes
          | otherwise = do
              tokens <- get (cellAt ("d" ++ show j)) :: A [Int]
              let [(ty,errs)] = foldl (step codes) [] tokens
              loop (codes ++ [100*ty+errs]) (j+1)
    loop [] (0::Int)
  ["leaf",x] -> get (cellAt x)
  ["end",x] -> pure [read x]
  ["first"] -> take 1 <$> get (cellAt "published")
  ["wrap",x] -> demand x
  ["publish",x] -> do
    xs <- demand x
    put (cellAt "published") xs
    pure xs
  ["observe",x,y] -> demand x <* demand y
  ["range",x,l,h] -> filter (\v -> read l <= v && v < read h) <$> demand x
  ["gate",k,x,y] -> do
    p <- get (cellAt "present") :: A [Int]
    if p == [1] then joinRoots x y else pure [read k]
  ["join",x,y] -> joinRoots x y
  ["merge",x,y] -> sort <$> joinRoots x y
  _ -> error (show op)
  where
    demand x = force (ts M.! x)
    joinRoots x y = (++) <$> demand x <*> demand y

drive :: Group -> Maybe (Observer [Int]) -> Bool -> Roots -> [[String]] -> A [String]
drive _ _ _ _ [] = pure []
drive gr handle capture ts (cmd:rest) = case cmd of
  "cell":x:vs -> put (cellAt x) (map read vs :: [Int]) >> next ts
  "task":x:body -> do
    t <- thunk x body (task ts)
    next (M.insert x t ts)
  ["sample",_] -> do
    counts <- countsV8
    (("SAMPLE " ++ show counts):) <$> next ts
  ["inspect",x] -> do
    xs <- get (cellAt x) :: A [Int]
    (("OUT " ++ show xs):) <$> next ts
  ["observe",x] -> do
    h <- observe gr (ts M.! x)
    _ <- checkpoint (ts M.! x)
    drive gr (Just h) capture ts rest
  ["batch",x] -> do
    stabilize gr
    _ <- if x == "paused" then pure Nothing else checkpoint (ts M.! x)
    next ts
  ["read",_] -> maybe (error "inactive") value handle >> next ts
  ["release",_] -> maybe (error "inactive") release handle >> next ts
  ["manual",x] -> force (ts M.! x) >> checkpoint (ts M.! x) >> next ts
  ["idle",_] -> next ts
  ["demand",x] -> do
    let root = ts M.! x
    xs <- force root
    _ <- if capture then checkpoint root else pure Nothing
    counts <- countsV8
    more <- next ts
    pure (("OUT " ++ show xs) : ("COUNTS " ++ show counts) : more)
  _ -> error (show cmd)
  where next roots = drive gr handle capture roots rest

main :: IO ()
main = do
  [plan,out,mode] <- getArgs
  steps <- map words . lines <$> readFile plan
  let (rows,h) = run History (group >>= \gr -> drive gr Nothing (mode == "on") M.empty steps)
  mapM_ putStrLn rows
  writeFile out h
