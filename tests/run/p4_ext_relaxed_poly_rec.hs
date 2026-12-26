{-# LANGUAGE RelaxedPolyRec #-}
module Main where

data Nest a = Leaf a | Branch (Nest (a, a))

depth :: Nest a -> Int
depth (Leaf _) = 0
depth (Branch b) = 1 + depth b

main :: IO ()
main = print (depth (Branch (Branch (Leaf ((1 :: Int, 2), (3, 4))))))
