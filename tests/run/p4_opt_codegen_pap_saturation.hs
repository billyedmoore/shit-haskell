module Main where

import System.Mem (performGC)

{-# NOINLINE combine8 #-}
combine8 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
combine8 a b c d e f g h = a*1 + b*2 + c*3 + d*4 + e*5 + f*6 + g*7 + h*8

-- Over-saturated call target: takes 2 args and returns a 3-arg function
{-# NOINLINE makeAdder #-}
makeAdder :: Int -> Int -> (Int -> Int -> Int -> Int)
makeAdder x y = \a b c -> x * 100 + y * 10 + a + b + c

{-# NOINLINE applyUnknown #-}
applyUnknown :: (Int -> Int -> Int) -> Int -> Int -> Int
applyUnknown f x y = f x y

main :: IO ()
main = do
  -- Build PAP step by step across GC
  let p1 = combine8 1
      p2 = p1 2
      p3 = p2 3 4
      p5 = p3 5
  performGC
  let p6 = p5 6
      p7 = p6 7
  performGC
  let r1 = p7 8
      r2 = makeAdder 3 4 5 6 7
      paps = [combine8 k 1 2 3 4 5 | k <- [1..5]]
  performGC
  let r3 = map (\f -> applyUnknown f 6 7) paps
  print (r1, r2, r3)
