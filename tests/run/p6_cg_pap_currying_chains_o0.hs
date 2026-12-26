module Main where

{-# NOINLINE add5 #-}
add5 :: Int -> Int -> Int -> Int -> Int -> Int
add5 a b c d e = a + 10*b + 100*c + 1000*d + 10000*e

{-# NOINLINE apply1 #-}
apply1 :: (a -> b) -> a -> b
apply1 f x = f x

{-# NOINLINE apply2 #-}
apply2 :: (a -> b -> c) -> a -> b -> c
apply2 f x y = f x y

{-# NOINLINE apply3 #-}
apply3 :: (a -> b -> c -> d) -> a -> b -> c -> d
apply3 f x y z = f x y z

main :: IO ()
main = do
  let p1 = add5 1
      p2 = apply1 p1 2
      p3 = apply2 p2 3 4
      r1 = apply1 p3 5
      r2 = apply3 (add5 1 2) 3 4 5
      r3 = apply2 (apply3 add5 1 2 3) 4 5
      r4 = (apply1 add5 1) 2 3 4 5
  print (r1, r2, r3, r4)
