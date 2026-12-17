module Main where
import Adapton
import Chunking
import Trees
import ListTree
import Typecheck
import System.Environment
main :: IO ()
main = do
  [kind,n,k,seed,extra,edits,path] <- getArgs
  tape <- if kind=="grid" then getContents else pure ""
  let program = case kind of
        "grid" -> grid tape
        "rename" -> rename (read k) (read edits)
        "scope" -> scoped (read k) (read edits)
        "mergesort" -> sortExperiment (read n) (read k) (read seed) (read extra) (read edits)
        "listtree-list" -> listExperiment False False (read n) (read k) (read seed) (read edits)
        "listtree-tree" -> listExperiment False True (read n) (read k) (read seed) (read edits)
        "mergesort-list" -> listExperiment True False (read n) (read k) (read seed) (read edits)
        "mergesort-tree" -> listExperiment True True (read n) (read k) (read seed) (read edits)
        "typecheck" -> typeExperiment (read n) (read k) (read edits)
        _ -> error kind
      (rows,h) = run History program
  mapM_ (putStrLn . ("OUT "++) . show) rows
  writeFile path h
