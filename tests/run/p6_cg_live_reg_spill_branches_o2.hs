{-# LANGUAGE MagicHash #-}
module Main where
import GHC.Exts

{-# NOINLINE compute #-}
compute :: Int -> Int -> Int -> Int -> Double -> Double -> Double -> Double -> (Int, Double)
compute a b c d x y z w =
  let !i1 = a + b
      !i2 = b + c
      !i3 = c + d
      !i4 = d + a
      !d1 = x + y
      !d2 = y + z
      !d3 = z + w
      !d4 = w + x
      xs = [i1, i2, i3, i4]
  in case sum xs > 10 of
       True  -> (a + b + c + d + i1 + i2 + i3 + i4 + length xs, x + y + z + w + d1 + d2 + d3 + d4)
       False -> (a * b + c * d + i1 - i2 + i3 - i4, d1 * d2 + d3 * d4 + x - w)

main :: IO ()
main = do
  print (compute 1 2 3 4 0.5 1.5 2.5 3.5)
  print (compute 5 6 7 8 1.0 2.0 3.0 4.0)
