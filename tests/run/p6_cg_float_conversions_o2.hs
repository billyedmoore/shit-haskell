module Main where
import GHC.Float (double2Float, float2Double)

main :: IO ()
main = do
  let vals = [-3.7, -3.5, -2.5, -0.5, 0.0, 0.5, 2.5, 3.5, 3.7 :: Double]
  print (map (truncate :: Double -> Int) vals)
  print (map (round :: Double -> Int) vals)
  print (map (floor :: Double -> Int) vals)
  print (map (ceiling :: Double -> Int) vals)
  print (decodeFloat (1.5 :: Double), encodeFloat 3 (-1) :: Double)
  print (decodeFloat (-0.25 :: Float), encodeFloat (-1) (-2) :: Float)
  print (float2Double (double2Float 1.25))
