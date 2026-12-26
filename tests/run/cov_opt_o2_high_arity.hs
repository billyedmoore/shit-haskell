{-# LANGUAGE BangPatterns #-}
module Main where

{-# NOINLINE combine9 #-}
combine9 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
combine9 a b c d e f g h i =
  a + 2*b + 3*c + 4*d + 5*e + 6*f + 7*g + 8*h + 9*i

{-# NOINLINE applyChain #-}
applyChain :: (Int -> Int -> Int -> Int) -> Int -> Int
applyChain f x = f x (x + 1) (x + 2)

main :: IO ()
main = do
  let p3 = combine9 1 2 3
      p6 = p3 4 5 6
  print (p6 7 8 9)
  print (map (applyChain p6) [1..10])
  let fs = [combine9 i (i+1) (i+2) (i+3) (i+4) (i+5) | i <- [1..5]]
  print [f 10 20 30 | f <- fs]
