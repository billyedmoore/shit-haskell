module Main where

import Control.DeepSeq
import Control.Exception (ErrorCall(..), catch, evaluate)

data Tree a = Leaf a | Node (Tree a) (Tree a) deriving (Eq, Show)

instance NFData a => NFData (Tree a) where
  rnf (Leaf x)   = rnf x
  rnf (Node l r) = rnf l `seq` rnf r

catchErr :: a -> IO String
catchErr x = (evaluate x >> pure "ok") `catch` \(ErrorCall m) -> pure ("err:" ++ m)

main :: IO ()
main = do
  let good = Node (Leaf (1 :: Int)) (Node (Leaf 2) (Leaf 3))
      bad  = Node (Leaf (1 :: Int)) (Node (Leaf (error "deep-boom")) (Leaf 3))
  r1 <- catchErr (bad `seq` (0 :: Int))
  r2 <- catchErr (bad `deepseq` (0 :: Int))
  r3 <- catchErr (force good)
  r4 <- catchErr (id $!! [1, error "list-boom" :: Int])
  print (r1, r2, r3, r4)
