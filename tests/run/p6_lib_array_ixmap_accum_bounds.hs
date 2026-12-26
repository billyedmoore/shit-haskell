module Main where
import Control.Exception (SomeException, evaluate, try)
import Data.Array

main :: IO ()
main = do
  let hist = accumArray (+) (0 :: Int) ('a', 'e') [('a', 1), ('c', 2), ('a', 4), ('e', 10)]
  print (assocs hist)
  let base = listArray (0 :: Int, 3) [10, 20, 30, 40 :: Int]
      rev  = ixmap (0, 3) (\i -> 3 - i) base
  print (elems rev)
  r <- try (evaluate (base ! 99)) :: IO (Either SomeException Int)
  print (either (const "OOB") show r)
