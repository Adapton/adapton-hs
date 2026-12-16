module Main where

import Adapton
import Control.DeepSeq (force)
import qualified Adapton as A
import Control.Exception (evaluate)
import Control.Monad (forM, forM_, unless)
import Data.List (sort)
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Mem (performGC)

type Block = [Int]
type Edit = (Int, Block)

blocks :: [Int] -> [Block]
blocks [] = []
blocks xs = let (a,b) = splitAt 256 xs in a : blocks b

merge :: Block -> Block -> Block
merge [] ys = ys
merge xs [] = xs
merge (x:xs) (y:ys)
  | x <= y = x : merge xs (y:ys)
  | otherwise = y : merge (x:xs) ys

-- Force every requested prefix before proceeding to the next edit.
program :: Int -> [Block] -> [Edit] -> A [Block]
program cap input edits = do
  cells <- forM (zip [0::Int ..] input) $ \(i,xs) -> cell ("x" ++ show i) xs
  let build i [c] = thunk ("t" ++ show i) c $ \x -> take cap . sort <$> get x
      build i cs = do
        let (ls,rs) = splitAt (length cs `div` 2) cs
        l <- build (2*i) ls
        r <- build (2*i+1) rs
        thunk ("t" ++ show i) (l,r) $ \(a,b) -> do
          x <- A.force a
          y <- A.force b
          pure (take cap (merge x y))
  root <- build (1::Int) cells
  let observe = do
        row <- A.force root
        evaluateRow row
      evaluateRow row = Control.DeepSeq.force row `seq` pure row
  first <- observe
  rest <- forM edits $ \(i,xs) -> put (cells !! i) xs >> observe
  pure (first:rest)

plain :: [Block] -> [Edit] -> [Block]
plain xs edits = map (sort . concat) (scanl replace xs edits)
  where replace bs (i,v) = take i bs ++ (v:drop (i+1) bs)

measure :: IO [Block] -> IO (Integer,[Block])
measure action = do
  performGC
  start <- getMonotonicTimeNSec
  rows <- action >>= evaluate . Control.DeepSeq.force
  stop <- getMonotonicTimeNSec
  pure (toInteger (stop-start),rows)

trial :: Bool -> [Int] -> IO ()
trial historyMode [n,seed,m,rotation] = do
  let raw = tail (iterate (\x -> (48271*x) `mod` 2147483647) seed)
  xs <- evaluate (Control.DeepSeq.force (blocks (take n raw)))
  edits <- evaluate (Control.DeepSeq.force
    [(p,(-i-1):tail (xs !! p)) | i <- [0..m-1], let p = (11+37*i) `mod` length xs])
  let modes = [0,256,n `div` 10,n]
      sample 0 = measure (pure (plain xs edits))
      sample limit = measure $ do
        let (rows,h) = run (if historyMode then History else Performance) (program limit xs edits)
        if historyMode then evaluate (length h) >> pure rows else pure rows
  samples <- forM (take 4 (drop rotation (cycle modes))) $ \limit -> do
    result <- sample limit
    pure (limit,result)
  let Just (_,expected) = lookup 0 samples
  forM_ modes $ \limit -> do
    let Just (t,rows) = lookup limit samples
    unless (limit==0 || rows==map (take limit) expected) (error "wrong prefix")
    putStr (show t ++ " ")
  putStrLn ""
trial _ _ = error "expected size, seed, edits and rotation"

main :: IO ()
main = do
  args <- getArgs
  getContents >>= mapM_ (trial (args==["history"]) . map read . words) . lines
