module Main where
import Adapton
import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (unless)
import Data.List (isInfixOf)

program :: A [Int]
program = do
  input <- cell "input" (2::Int,0::Int)
  parity <- thunk "parity" input $ \c -> mod <$> getAt "fst" fst c <*> pure 2
  result <- thunk "result" parity $ \t -> (+10) <$> force t
  a <- force result
  put input (2,1)
  b <- timed "unrelated" (force result)
  put input (4,1)
  c <- timed "same parity" (force result)
  put input (5,1)
  d <- timed "changed" (force result)
  pure [a,b,c,d]

quietSibling :: A Bool
quietSibling = do
  x <- cell "x" (0 :: Int)
  y <- cell "y" (0 :: Int)
  total <- thunk "sum" (x,y) $ \(a,b) -> (+) <$> get a <*> get b
  root <- thunk "root" total force
  first <- force root
  checks <- mapM (step x root) [1..100]
  put y 7
  lastValue <- force root
  pure (first == 0 && and checks && lastValue == 7)
  where
    step x root i = do
      put x (i `mod` 2)
      value <- force root
      n <- readerCount
      pure (value == i `mod` 2 && n == 3)

main :: IO ()
main = do
  unless (fst (run Performance quietSibling)) (error "quiet sibling reader retention")
  let (xs,history) = run History program
      (ys,quiet) = run Performance program
  unless (xs == [10,10,10,11] && xs == ys) (fail "incorrect repair")
  unless (quiet == "{\"events\":[],\"nodes\":[],\"edges\":[]}") (fail "history in performance mode")
  let check label counts = unless (("\"span\":\""++label++"\",\"counts\":"++counts) `isInfixOf` history) (fail label)
  check "unrelated" "[0,0,1,0,0,1]"
  check "same parity" "[0,1,1,0,1,1]"
  check "changed" "[0,1,2,0,2,1]"

  let reject message action = do
        outcome <- try (evaluate (fst (run Performance action))) :: IO (Either ErrorCall ())
        case outcome of
          Left err | message `isInfixOf` show err -> pure ()
          _ -> fail ("expected " ++ message)
  reject "incompatible binding" $ do
    _ <- cell "x" True
    _ <- cell "x" (1 :: Int)
    pure ()
  reject "incompatible binding" $ do
    _ <- thunk "x" () (const (pure True))
    _ <- thunk "x" () (const (pure (1 :: Int)))
    pure ()
  reject "replacing active thunk" $ do
    t <- thunk "self" False $ \_ -> do
      _ <- thunk "self" True (const (pure ()))
      pure ()
    force t
