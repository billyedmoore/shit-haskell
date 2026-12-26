{-# LANGUAGE MagicHash #-}
module Main where

import GHC.Exts

-- 12-argument function (far exceeds x86-64 6 int / 8 float arg registers!)
{-# NOINLINE add12 #-}
add12 :: Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int -> Int
add12 a b c d e f g h i j k l =
  a + b*2 + c*3 + d*4 + e*5 + f*6 + g*7 + h*8 + i*9 + j*10 + k*11 + l*12

-- 10-argument mixed Int/Double function
{-# NOINLINE mix10 #-}
mix10 :: Int -> Double -> Int -> Double -> Int -> Double -> Int -> Double -> Int -> Double -> Double
mix10 i1 d1 i2 d2 i3 d3 i4 d4 i5 d5 =
  fromIntegral (i1 + i2 + i3 + i4 + i5) + d1 + d2*2 + d3*3 + d4*4 + d5*5

-- Oversaturated call: function taking 4 args returning a function taking 6 args
{-# NOINLINE overSat #-}
overSat :: Int -> Int -> Int -> Int -> (Int -> Int -> Int -> Int -> Int -> Int -> Int)
overSat a b c d =
  let base = a * 1000 + b * 100 + c * 10 + d
  in \e f g h i j -> base + e + f*2 + g*3 + h*4 + i*5 + j*6

-- Closure capturing 14 free variables
{-# NOINLINE mkBigClosure #-}
mkBigClosure :: Int -> (Int -> Int)
mkBigClosure s =
  let v1 = s + 1; v2 = s + 2; v3 = s + 3; v4 = s + 4; v5 = s + 5
      v6 = s + 6; v7 = s + 7; v8 = s + 8; v9 = s + 9; v10 = s + 10
      v11 = s + 11; v12 = s + 12; v13 = s + 13; v14 = s + 14
  in \x -> x + v1 + v2 + v3 + v4 + v5 + v6 + v7 + v8 + v9 + v10 + v11 + v12 + v13 + v14

-- Unboxed 10-arg function
{-# NOINLINE addUnboxed10 #-}
addUnboxed10 :: Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int# -> Int#
addUnboxed10 a b c d e f g h i j =
  a +# b +# c +# d +# e +# f +# g +# h +# i +# j

{-# NOINLINE apply1 #-}
apply1 :: (a -> b) -> a -> b
apply1 f x = f x

main :: IO ()
main = do
  -- Direct saturated call
  print (add12 1 2 3 4 5 6 7 8 9 10 11 12)
  -- Staged PAP chain (1, 3, 2, 4, 2 args)
  let p1 = add12 1
      p4 = p1 2 3 4
      p6 = apply1 (apply1 p4 5) 6
      p10 = p6 7 8 9 10
  print (p10 11 12)
  print (p10 0 1, p10 2 3)
  -- Mixed Int/Double PAP
  let m5 = mix10 1 0.5 2 1.5 3
  print (m5 2.5 4 3.5 5 4.5)
  -- Oversaturated direct call + staged call
  print (overSat 1 2 3 4 5 6 7 8 9 10)
  let os = overSat 1 2 3 4
  print (os 5 6 7 8 9 10)
  -- Big closure
  let cl = mkBigClosure 100
  print (map cl [0, 1, 5, 10])
  -- 10 unboxed args
  print (I# (addUnboxed10 1# 2# 3# 4# 5# 6# 7# 8# 9# 10#))
