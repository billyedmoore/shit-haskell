{-# LANGUAGE GADTs, DataKinds #-}
module Main where

data Tag = A | B
data G t where
  GA :: Int -> G 'A
  GB :: Bool -> G 'B

data Wrap t = Wrap (G t)

bad :: Wrap 'A -> Int
bad (Wrap (GA n)) = n
bad (Wrap (GB _)) = 0

main :: IO ()
main = print (bad (Wrap (GA 1)))
