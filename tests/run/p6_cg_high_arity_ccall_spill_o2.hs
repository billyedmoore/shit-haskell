{-# LANGUAGE ForeignFunctionInterface #-}
module Main where
import Foreign.C.Types

foreign import ccall unsafe "math.h fma" c_fma :: CDouble -> CDouble -> CDouble -> CDouble
foreign import ccall unsafe "math.h hypot" c_hypot :: CDouble -> CDouble -> CDouble

{-# NOINLINE calc #-}
calc :: Int -> Int -> Int -> Double -> Double -> Double -> Double -> (Int, Double)
calc a b c x y z w =
  let r1 = realToFrac (c_fma (realToFrac x) (realToFrac y) (realToFrac z)) :: Double
      r2 = realToFrac (c_hypot (realToFrac r1) (realToFrac w)) :: Double
  in (a + b * 2 + c * 3, r1 + r2 + x + y + z + w)

main :: IO ()
main = print [calc i (i+1) (i+2) (fromIntegral i) 2.0 3.0 4.0 | i <- [1..10]]
