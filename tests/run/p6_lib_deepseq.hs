{-# LANGUAGE DeriveGeneric, DeriveAnyClass #-}
module Main where
import Control.DeepSeq
import Control.Exception (SomeException, evaluate, try)
import GHC.Generics (Generic)

data Tree = Leaf Int | Node Tree Tree deriving (Generic, NFData)

main :: IO ()
main = do
  let bad = Node (Leaf 1) (Leaf (error "deep-boom"))
      good = Node (Leaf 1) (Leaf 2)
  r1 <- try (evaluate (rnf good)) :: IO (Either SomeException ())
  r2 <- try (evaluate (rnf bad)) :: IO (Either SomeException ())
  print (either (const "EXN") (const "OK") r1)
  print (either (const "EXN") (const "OK") r2)
  print (force ([1, 2, 3 :: Int], "ok"))
