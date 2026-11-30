module Main where

{-# NOINLINE walk #-}
walk :: (Bool -> Int -> Int) -> Bool -> Int -> Int -> Int
walk callback flag n x
  | n <= 0 = x
  | otherwise = 1 + callback flag (walk callback flag (n - 1) x)

{-# NOINLINE onBranch #-}
onBranch :: Bool -> Int -> Int
onBranch flag x = if flag then x + 1 else 0

main :: IO ()
main = do
  print (walk onBranch True 3 10)
  print (walk onBranch False 1 undefined)
