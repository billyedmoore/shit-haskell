{-# LANGUAGE DeriveAnyClass, DeriveGeneric #-}
module Main where
import Control.DeepSeq
import Control.Exception (SomeException, catch, evaluate)
import GHC.Generics (Generic)

data Node = Node Int [Int] deriving (Show, Generic, NFData)

catchBoom :: a -> IO String
catchBoom x = (evaluate x >> pure "ok") `catch` (\(_ :: SomeException) -> pure "boom")

main :: IO ()
main = do
  let bad = Node 1 [2, error "deep-boom", 3]
  putStrLn =<< catchBoom bad
  putStrLn =<< catchBoom (force bad)
  print (rnf (Node 1 [2, 3, 4]))
