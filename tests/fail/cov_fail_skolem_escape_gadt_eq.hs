{-# LANGUAGE GADTs #-}
module Main where
data Tag a where
  TInt :: Tag Int
  TBool :: Tag Bool
-- Local equality (a ~ Int) holds in first branch, NOT in second!
bad :: Tag a -> a -> Int
bad TInt x = x + 1
bad TBool x = x + 1
main :: IO ()
main = pure ()
