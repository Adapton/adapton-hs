import Adapton
import Data.List (sort)
import qualified Data.Map.Strict as M
import System.Environment (getArgs)

type Roots = M.Map String (Thunk [Int])

task :: Roots -> [String] -> A [Int]
task ts op = case op of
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

drive :: Bool -> Roots -> [[String]] -> A [String]
drive _ _ [] = pure []
drive capture ts (cmd:rest) = case cmd of
  "cell":x:vs -> put (cellAt x) (map read vs :: [Int]) >> next ts
  "task":x:body -> do
    t <- thunk x body (task ts)
    next (M.insert x t ts)
  ["demand",x] -> do
    let root = ts M.! x
    xs <- force root
    _ <- if capture then checkpoint root else pure Nothing
    counts <- countsV8
    more <- next ts
    pure (("OUT " ++ show xs) : ("COUNTS " ++ show counts) : more)
  _ -> error (show cmd)
  where next roots = drive capture roots rest

main :: IO ()
main = do
  [plan,out,mode] <- getArgs
  steps <- map words . lines <$> readFile plan
  let (rows,h) = run History (drive (mode == "on") M.empty steps)
  mapM_ putStrLn rows
  writeFile out h
