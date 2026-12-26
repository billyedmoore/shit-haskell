module Main where

import System.Mem (performGC)

{-# NOINLINE tenArgs #-}
tenArgs :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
tenArgs a b c d e f g h i j =
  a + b*2 + c*3 + d*4 + e*5 + f*6 + g*7 + h*8 + i*9 + j*10

-- Function whose static arity is 2 but returns a 3-arg closure (tests over-application)
{-# NOINLINE curriedOver #-}
curriedOver :: Int -> Int -> (Int -> Int -> Int -> Int)
curriedOver a b =
  let base = a * 100 + b
  in \c d e -> base + c * 10 + d + e * 1000

{-# NOINLINE applyUnknown1 #-}
applyUnknown1 :: (a -> b) -> a -> b
applyUnknown1 f x = f x

{-# NOINLINE applyUnknown3 #-}
applyUnknown3 :: (a -> b -> c -> d) -> a -> b -> c -> d
applyUnknown3 f x y z = f x y z

{-# NOINLINE applyUnknown5 #-}
applyUnknown5 :: (Int -> Int -> Int -> Int -> Int -> Int) -> Int -> Int -> Int -> Int -> Int -> Int
applyUnknown5 f a b c d e = f a b c d e

main :: IO ()
main = do
  let p1 = tenArgs 1
      p3 = p1 2 3
  performGC
  let p6 = applyUnknown3 p3 4 5 6
  performGC
  let p8 = p6 7 8
      r1 = applyUnknown1 (p8 9) 10
      -- Over-application through unknown higher-order call and direct call
      r2 = curriedOver 3 4 5 6 7
      r3 = applyUnknown5 curriedOver 3 4 5 6 7
      -- Store heterogeneous PAPs in a list
      paps = [ tenArgs 1 2 3 4 5 6 7 8 9
             , curriedOver 1 2 3 4
             , applyUnknown3 (tenArgs 1 1 1 1 1 1) 1 1 1
             ]
  performGC
  print (r1, r2, r3, map ($ 10) paps)
